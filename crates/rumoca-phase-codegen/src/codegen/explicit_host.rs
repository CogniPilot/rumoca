//! Admission of the explicit-RHS host targets, the built-in C and CasADi ODE
//! targets.
//!
//! Every fact compared here is typed and issued where the view is built: the
//! refresh view's facts (`me_projection::RefreshAdmission`) and the Solve IR
//! blocks the same templates print. A gate only compares those facts with
//! what its target prints, before any template renders, so a template never
//! decides what a target supports. A refusal is anchored on the source of the
//! offending block, or, for a shape of the whole view, on the first refresh
//! block.

use std::sync::Arc;

use rumoca_core::Span;
use rumoca_ir_solve as solve;

use super::me_projection::{InitAdmission, RefreshAdmission, StepAdmission};
use crate::errors::CodegenError;

/// The typed sources an explicit-RHS host is admitted on: the complete
/// model, and the facts of its refresh view when the renderer built one.
#[derive(Debug, Clone)]
pub(super) struct HostSources {
    pub(super) model: Arc<solve::SolveModel>,
    pub(super) refresh: Option<Arc<RefreshAdmission>>,
}

fn refuse(message: &str, span: Option<Span>) -> CodegenError {
    CodegenError::dae_preparation_failed(message, span)
}

fn without_model() -> CodegenError {
    refuse(
        "unsupported-feature:explicit_host: an explicit-RHS target is admitted only on a \
         complete Solve model",
        None,
    )
}

fn implicit_block(span: Option<Span>) -> CodegenError {
    refuse(
        "unsupported-feature:residual_equations: an explicit-RHS target settles only affine or \
         exact singleton algebraic blocks; this model needs a nonlinear solve",
        span,
    )
}

fn shape(error: impl std::fmt::Display) -> CodegenError {
    CodegenError::template(error.to_string())
}

/// The output count of the exact algebraic assignment block the templates
/// print, or `None` when not every algebraic slot has an exact assignment.
fn exact_assignments(model: &solve::SolveModel) -> Result<Option<usize>, CodegenError> {
    super::solve_lazy::explicit_algebraic_assignment_block(&model.problem, Some(&model.pure_calls))?
        .map(|block| block.len().map_err(shape))
        .transpose()
}

/// Every tensor load of `block`'s scalar programs reads a single lane.
fn block_loads_single_lane(block: &solve::ComputeBlock) -> Result<bool, CodegenError> {
    let scalar = rumoca_eval_solve::to_scalar_program_block(block)?;
    Ok(scalar
        .programs()
        .iter()
        .all(|program| solve::tensor_loads_are_single_lane(program)))
}

fn single_lane_loads(single_lane: bool, span: Option<Span>) -> Result<(), CodegenError> {
    if single_lane {
        return Ok(());
    }
    Err(refuse(
        "unsupported-feature:casadi_affine_derivative: tensor load is not an undifferentiated Y \
         or P span",
        span,
    ))
}

/// The built-in C ODE target: one chart without a state manifold, refresh
/// blocks it settles explicitly, and an initialization that publishes no
/// projected parameter.
pub(super) fn c_ode(host: Option<&HostSources>) -> Result<(), CodegenError> {
    let host = host.ok_or_else(without_model)?;
    let Some(refresh) = host.refresh.as_deref() else {
        return Err(refuse(
            "unsupported-feature:projection-kernel: the C ODE target is admitted only on its ME \
             refresh view",
            None,
        ));
    };
    let projection = refresh.init.as_ref();
    let shared_refresh = !refresh.blocks.is_empty() && exact_assignments(&host.model)?.is_none();
    if (projection.is_some() || shared_refresh) && (refresh.state_manifold || refresh.switching) {
        return Err(refuse(
            "unsupported-feature:initialization: C ODE projection requires a single chart without a \
             state manifold",
            refresh.first_span(),
        ));
    }
    if shared_refresh
        && let Some(block) = refresh
            .blocks
            .iter()
            .position(|block| !block.settles_explicitly())
    {
        return Err(implicit_block(refresh.block_span(block)));
    }
    if projection.is_some_and(|init| init.publishes_parameter) {
        return Err(refuse(
            "unsupported-feature:initialization: C ODE init_state cannot publish projected parameter \
             values",
            refresh.first_span(),
        ));
    }
    Ok(())
}

/// The built-in CasADi ODE target: a settled initialization it can replay,
/// and, for the numeric affine refresh, a single-chart view whose every
/// projected block, plan step and scalar program it prints.
pub(super) fn casadi(host: Option<&HostSources>, affine: bool) -> Result<(), CodegenError> {
    let host = host.ok_or_else(without_model)?;
    let (model, refresh) = (host.model.as_ref(), host.refresh.as_deref());
    let span = refresh.and_then(RefreshAdmission::first_span);
    if affine {
        let pure_calls = Some(&model.pure_calls);
        let initialization = super::solve_lazy::initialization_blocks(&model.problem, pure_calls)?;
        if let Some(block) = initialization.parameters
            && block.len().map_err(shape)? > 0
        {
            single_lane_loads(block_loads_single_lane(&block)?, span)?;
        }
    }
    let init = refresh.and_then(|refresh| refresh.init.as_ref().map(|init| (refresh, init)));
    if let Some((refresh, init)) = init {
        initialization(model, refresh, init)?;
    }
    if !affine {
        return Ok(());
    }
    let refresh = match refresh {
        Some(refresh) if !refresh.switching && !refresh.state_manifold && init.is_none() => refresh,
        _ => {
            return Err(refuse(
                "unsupported-feature:casadi_affine_derivative: requires a checked single-chart \
                 derivative view without manifold or initialization projection",
                span,
            ));
        }
    };
    single_lane_loads(refresh.single_lane_loads, span)?;
    for plan in &refresh.plans {
        refresh_plan(refresh, plan)?;
    }
    let pure_calls = Some(&model.pure_calls);
    let derivative = &model.problem.continuous.derivative_rhs;
    let single_lane = match super::solve_lazy::scalar_lowered_block(derivative, pure_calls)? {
        Some(scalar) => block_loads_single_lane(&scalar)?,
        None => block_loads_single_lane(derivative)?,
    };
    single_lane_loads(single_lane, span)
}

fn initialization(
    model: &solve::SolveModel,
    refresh: &RefreshAdmission,
    init: &InitAdmission,
) -> Result<(), CodegenError> {
    if init.settled && !matches!(exact_assignments(model)?, Some(outputs) if outputs > 0) {
        return Err(refuse(
            "unsupported-feature:initialization: settled CasADi projection requires checked exact \
             algebraic assignments",
            refresh.first_span(),
        ));
    }
    if init.settled
        && let Some(&block) = init.tangent_blocks.iter().find(|&&block| {
            !refresh
                .blocks
                .get(block)
                .is_some_and(|block| block.singleton_exact)
        })
    {
        return Err(refuse(
            "unsupported-feature:initialization: CasADi cannot propagate an implicit algebraic \
             projection tangent",
            refresh.block_span(block),
        ));
    }
    if init.refreshes_delays || init.binding_tangents {
        return Err(refuse(
            "unsupported-feature:initialization: CasADi checked initialization does not yet \
             support delay or binding tangents",
            refresh.first_span(),
        ));
    }
    if init.publishes_non_state {
        return Err(refuse(
            "unsupported-feature:initialization: CasADi init_state cannot publish a projected \
             parameter or algebraic state",
            refresh.first_span(),
        ));
    }
    Ok(())
}

/// One refresh plan of the affine view: a complete plan that invalidates no
/// earlier block, and steps the target prints.
fn refresh_plan(
    refresh: &RefreshAdmission,
    plan: &super::me_projection::PlanAdmission,
) -> Result<(), CodegenError> {
    let Some(complete) = &plan.complete else {
        return Err(refuse(
            "unsupported-feature:casadi_affine_derivative: missing complete refresh plan",
            refresh.first_span(),
        ));
    };
    for entry in complete {
        if entry.invalidates_earlier {
            return Err(refuse(
                "unsupported-feature:casadi_affine_derivative: complete plan invalidates an \
                 earlier block",
                refresh.block_span(entry.block),
            ));
        }
        projected_block(refresh, entry.block)?;
    }
    for step in &plan.steps {
        match *step {
            StepAdmission::Assignments | StepAdmission::ProjectComplete => {}
            StepAdmission::Project {
                block,
                seeded: false,
            } => projected_block(refresh, block)?,
            StepAdmission::Project { seeded: true, .. } => {
                return Err(refuse(
                    "unsupported-feature:casadi_affine_derivative: unsupported projection seed or \
                     step",
                    refresh.first_span(),
                ));
            }
        }
    }
    Ok(())
}

/// A block the affine refresh projects: settled explicitly, and an exact
/// singleton answered by a residual row or a checked isolator.
fn projected_block(refresh: &RefreshAdmission, index: usize) -> Result<(), CodegenError> {
    let span = refresh.block_span(index);
    let Some(block) = refresh.blocks.get(index) else {
        return Err(implicit_block(span));
    };
    if !block.settles_explicitly() {
        return Err(implicit_block(span));
    }
    if block.singleton_exact && !block.checked_isolator {
        return Err(refuse(
            "unsupported-feature:casadi_affine_derivative: exact singleton has no checked isolator",
            span,
        ));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{c_ode, casadi};

    /// A renderer without a complete model issues no facts, and an absent
    /// fact refuses: neither target is admitted by default.
    #[test]
    fn hosts_without_typed_sources_refuse() {
        assert!(c_ode(None).is_err());
        assert!(casadi(None, false).is_err());
        assert!(casadi(None, true).is_err());
    }
}
