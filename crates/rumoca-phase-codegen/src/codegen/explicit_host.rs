//! Admission of the explicit-RHS host targets, the built-in C, Rust and
//! CasADi ODE targets.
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

/// The C ODE target prints a refresh either as scalar exact assignments or as
/// the shared refresh kernel's blocks. With neither, a model that has
/// algebraic or output slots would leave them unset, so it is refused: at the
/// assignment whose scalar lowering was refused when there is one.
fn unprinted_refresh(model: &solve::SolveModel) -> Result<(), CodegenError> {
    if super::solve_lazy::non_state_scalar_count(&model.problem) == 0 {
        return Ok(());
    }
    Err(
        match super::solve_lazy::unlowered_algebraic_assignment(
            &model.problem,
            Some(&model.pure_calls),
        ) {
            Some(row) => row.error("exact_algebraic_assignments"),
            None => refuse(
                "unsupported-feature:exact_algebraic_assignments: the C ODE refresh has neither \
                 scalar exact assignments nor a shared refresh block for its algebraic and output \
                 slots",
                None,
            ),
        },
    )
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

/// Whether the shared refresh settles the algebraics of an explicit-RHS
/// host: the model has no exact scalar assignment block, and its refresh
/// view has work, either blocks or plan steps that assign through calls the
/// scalar block cannot print. The templates print this fact; they do not
/// derive it.
pub(super) fn shared_refresh(host: &HostSources) -> Result<bool, CodegenError> {
    let Some(refresh) = host.refresh.as_deref() else {
        return Ok(false);
    };
    Ok(refresh_has_work(refresh) && exact_assignments(&host.model)?.is_none())
}

/// Whether `refresh` gives the shared refresh work: blocks, or plan steps
/// that assign through calls the scalar block cannot print.
fn refresh_has_work(refresh: &RefreshAdmission) -> bool {
    !refresh.blocks.is_empty() || !refresh.plans[1].steps.is_empty()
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
    let exact = exact_assignments(&host.model)?;
    let has_work = refresh_has_work(refresh);
    if exact.is_none() && !has_work {
        unprinted_refresh(&host.model)?;
    }
    let shared_refresh = has_work && exact.is_none();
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

/// The built-in Rust ODE target on the shared refresh: one chart without a
/// state manifold, no initialization projection, no runtime binding update,
/// and plans of assignment steps only. Its template prints those steps with
/// the typed pure-call owners; it prints no refresh block, so a block is
/// refused at its source.
pub(super) fn rust_ode(host: Option<&HostSources>) -> Result<(), CodegenError> {
    let host = host.ok_or_else(without_model)?;
    let Some(refresh) = host.refresh.as_deref() else {
        return Err(refuse(
            "unsupported-feature:projection-kernel: the Rust ODE target is admitted only on its \
             ME refresh view",
            None,
        ));
    };
    if exact_assignments(&host.model)?.is_none() && !refresh_has_work(refresh) {
        unprinted_refresh(&host.model)?;
    }
    if refresh.init.is_some() {
        return Err(refuse(
            "unsupported-feature:initialization: the Rust ODE target prints no initialization \
             projection",
            refresh.first_span(),
        ));
    }
    if refresh.state_manifold || refresh.switching {
        return Err(refuse(
            "unsupported-feature:projection-kernel: the Rust ODE refresh requires a single chart \
             without a state manifold",
            refresh.first_span(),
        ));
    }
    if !refresh.blocks.is_empty() {
        return Err(refuse(
            "unsupported-feature:residual_equations: the Rust ODE refresh prints assignment steps \
             only, not an algebraic block",
            refresh.block_span(0),
        ));
    }
    let only_assignments = |plan: &super::me_projection::PlanAdmission| {
        plan.complete.is_none()
            && plan
                .steps
                .iter()
                .all(|step| matches!(step, StepAdmission::Assignments))
    };
    if !refresh.plans.iter().all(only_assignments) {
        return Err(refuse(
            "unsupported-feature:residual_equations: the Rust ODE refresh prints assignment steps \
             only, not a projection step",
            refresh.first_span(),
        ));
    }
    if !host
        .model
        .problem
        .initialization
        .update_targets()
        .is_empty()
    {
        return Err(refuse(
            "unsupported-feature:projection-kernel: the Rust ODE refresh applies no runtime \
             parameter binding update",
            None,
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
        Ok(scalar) => block_loads_single_lane(&scalar)?,
        Err(_) => block_loads_single_lane(derivative)?,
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
    use std::sync::Arc;

    use rumoca_ir_solve as solve;

    use super::super::me_projection::{
        BlockAdmission, CompleteEntry, InitAdmission, PlanAdmission, RefreshAdmission,
        StepAdmission,
    };
    use super::{HostSources, c_ode, casadi, rust_ode, shape, shared_refresh};
    use crate::errors::CodegenError;

    /// A renderer without a complete model issues no facts, and an absent
    /// fact refuses: neither target is admitted by default.
    #[test]
    fn hosts_without_typed_sources_refuse() {
        assert!(c_ode(None).is_err());
        assert!(rust_ode(None).is_err());
        assert!(casadi(None, false).is_err());
        assert!(casadi(None, true).is_err());
    }

    fn block_span(index: usize) -> rumoca_core::Span {
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("explicit_host_fixture.mo"),
            10 * index,
            10 * index + 5,
        )
    }

    fn affine_block(index: usize) -> BlockAdmission {
        BlockAdmission {
            affine: true,
            singleton_exact: false,
            checked_isolator: false,
            span: Some(block_span(index)),
        }
    }

    /// A complete plan over every block, each projected unseeded.
    fn plan(blocks: usize) -> PlanAdmission {
        PlanAdmission {
            complete: Some(
                (0..blocks)
                    .map(|block| CompleteEntry {
                        block,
                        invalidates_earlier: false,
                    })
                    .collect(),
            ),
            steps: std::iter::once(StepAdmission::Assignments)
                .chain((0..blocks).map(|block| StepAdmission::Project {
                    block,
                    seeded: false,
                }))
                .chain(std::iter::once(StepAdmission::ProjectComplete))
                .collect(),
        }
    }

    fn view(blocks: Vec<BlockAdmission>) -> RefreshAdmission {
        let count = blocks.len();
        RefreshAdmission {
            blocks,
            switching: false,
            state_manifold: false,
            init: None,
            plans: [plan(count), plan(count)],
            single_lane_loads: true,
        }
    }

    fn host(refresh: RefreshAdmission) -> HostSources {
        HostSources {
            model: Arc::new(solve::SolveModel::default()),
            refresh: Some(Arc::new(refresh)),
        }
    }

    /// The refusal's source span: the gate anchors it on the offending block.
    fn refusal_span(error: CodegenError) -> Option<rumoca_core::Span> {
        match error {
            CodegenError::DaePreparationFailed { span, .. } => span,
            other => panic!("expected a located refusal, got {other}"),
        }
    }

    /// A refresh whose plans are assignment steps only, with no block.
    fn assigning() -> RefreshAdmission {
        let assignments = || PlanAdmission {
            complete: None,
            steps: vec![StepAdmission::Assignments],
        };
        RefreshAdmission {
            plans: [assignments(), assignments()],
            ..view(Vec::new())
        }
    }

    /// The Rust ODE refresh prints assignment steps only: a view of them is
    /// admitted, and a block (at its source), a projection step, a second
    /// chart, a state manifold or an initialization projection is refused.
    #[test]
    fn rust_ode_admits_assignment_steps_and_refuses_each_other_fact() {
        rust_ode(Some(&host(assigning()))).expect("assignment steps are admitted");

        let error = rust_ode(Some(&host(view(vec![affine_block(0)])))).unwrap_err();
        assert!(
            error.to_string().contains("not an algebraic block"),
            "{error}"
        );
        assert_eq!(refusal_span(error), Some(block_span(0)));

        let mut projecting = assigning();
        projecting.plans[0]
            .steps
            .push(StepAdmission::ProjectComplete);
        let error = rust_ode(Some(&host(projecting))).unwrap_err();
        assert!(
            error.to_string().contains("not a projection step"),
            "{error}"
        );

        let mut staged = assigning();
        staged.plans[1].complete = Some(Vec::new());
        let error = rust_ode(Some(&host(staged))).unwrap_err();
        assert!(
            error.to_string().contains("not a projection step"),
            "{error}"
        );

        for view in [
            RefreshAdmission {
                switching: true,
                ..assigning()
            },
            RefreshAdmission {
                state_manifold: true,
                ..assigning()
            },
        ] {
            let error = rust_ode(Some(&host(view))).unwrap_err();
            assert!(error.to_string().contains("single chart"), "{error}");
        }

        let initializing = RefreshAdmission {
            init: Some(InitAdmission {
                settled: false,
                publishes_parameter: false,
                publishes_non_state: false,
                refreshes_delays: false,
                binding_tangents: false,
                tangent_blocks: Vec::new(),
            }),
            ..assigning()
        };
        let error = rust_ode(Some(&host(initializing))).unwrap_err();
        assert!(
            error
                .to_string()
                .contains("unsupported-feature:initialization"),
            "{error}"
        );
    }
    /// The numeric CasADi refresh admits a single-chart view whose every
    /// projected block settles explicitly (affine, or an exact singleton with a
    /// checked isolator), and refuses each other fact at its own block.
    #[test]
    fn casadi_affine_refresh_admits_explicit_blocks_and_refuses_each_other_fact() {
        let isolated = BlockAdmission {
            affine: false,
            singleton_exact: true,
            checked_isolator: true,
            span: Some(block_span(1)),
        };
        casadi(Some(&host(view(vec![affine_block(0), isolated]))), true)
            .expect("affine and isolated exact singleton blocks are admitted");

        let implicit = BlockAdmission {
            affine: false,
            ..affine_block(1)
        };
        let error = casadi(Some(&host(view(vec![affine_block(0), implicit]))), true).unwrap_err();
        assert!(error.to_string().contains("residual_equations"), "{error}");
        assert_eq!(refusal_span(error), Some(block_span(1)));

        let unisolated = BlockAdmission {
            checked_isolator: false,
            ..isolated
        };
        let error = casadi(Some(&host(view(vec![affine_block(0), unisolated]))), true).unwrap_err();
        assert!(error.to_string().contains("no checked isolator"), "{error}");
        assert_eq!(refusal_span(error), Some(block_span(1)));

        let mut invalidating = view(vec![affine_block(0), affine_block(1)]);
        if let Some(complete) = invalidating.plans[0].complete.as_mut() {
            complete[1].invalidates_earlier = true;
        }
        let error = casadi(Some(&host(invalidating)), true).unwrap_err();
        assert!(
            error.to_string().contains("invalidates an earlier block"),
            "{error}"
        );
        assert_eq!(refusal_span(error), Some(block_span(1)));

        let mut seeded = view(vec![affine_block(0)]);
        seeded.plans[1].steps = vec![StepAdmission::Project {
            block: 0,
            seeded: true,
        }];
        let error = casadi(Some(&host(seeded)), true).unwrap_err();
        assert!(error.to_string().contains("projection seed"), "{error}");

        let mut incomplete = view(vec![affine_block(0)]);
        incomplete.plans[0].complete = None;
        let error = casadi(Some(&host(incomplete)), true).unwrap_err();
        assert!(
            error.to_string().contains("missing complete refresh plan"),
            "{error}"
        );

        let mut multi_lane = view(vec![affine_block(0)]);
        multi_lane.single_lane_loads = false;
        let error = casadi(Some(&host(multi_lane)), true).unwrap_err();
        assert!(error.to_string().contains("tensor load"), "{error}");
        assert_eq!(refusal_span(error), Some(block_span(0)));
    }

    /// A projected block the refresh view does not hold refuses as implicit.
    #[test]
    fn casadi_affine_refresh_refuses_a_plan_step_naming_a_missing_block() {
        let mut dangling = view(vec![affine_block(0)]);
        dangling.plans[0].steps.push(StepAdmission::Project {
            block: 7,
            seeded: false,
        });
        let error = casadi(Some(&host(dangling)), true).unwrap_err();
        assert!(error.to_string().contains("residual_equations"), "{error}");
        assert_eq!(refusal_span(error), None);
    }

    /// The C ODE target refreshes a shared view only when every block settles
    /// explicitly; an implicit block refuses at that block's source.
    #[test]
    fn c_ode_refuses_an_implicit_shared_refresh_block_at_its_source() {
        c_ode(Some(&host(view(vec![affine_block(0)])))).expect("an affine refresh is admitted");
        let implicit = BlockAdmission {
            affine: false,
            ..affine_block(1)
        };
        let error = c_ode(Some(&host(view(vec![affine_block(0), implicit])))).unwrap_err();
        assert!(error.to_string().contains("residual_equations"), "{error}");
        assert_eq!(refusal_span(error), Some(block_span(1)));
    }

    /// A refresh view without blocks still settles the algebraics through the
    /// shared refresh when its plan assigns (calls the scalar block cannot
    /// print); a view without blocks or steps has nothing to refresh.
    #[test]
    fn a_blockless_plan_that_assigns_selects_the_shared_refresh() {
        let assigning = RefreshAdmission {
            plans: [
                PlanAdmission::default(),
                PlanAdmission {
                    complete: None,
                    steps: vec![StepAdmission::Assignments],
                },
            ],
            ..view(Vec::new())
        };
        assert!(shared_refresh(&host(assigning)).expect("the view is admitted"));
        let idle = RefreshAdmission {
            plans: [PlanAdmission::default(), PlanAdmission::default()],
            ..view(Vec::new())
        };
        assert!(!shared_refresh(&host(idle)).expect("the view is admitted"));
    }

    /// A shape contract error from an issued block becomes a template error
    /// carrying its text.
    #[test]
    fn a_shape_contract_error_is_reported_as_a_template_error() {
        let contract = solve::SolveProblemShapeContractError::SchemaVersion {
            actual: 1,
            expected: 2,
        };
        let text = contract.to_string();
        let error = shape(contract);
        let CodegenError::TemplateError { message } = error else {
            panic!("expected a template error, got {error}");
        };
        assert_eq!(message, text);
    }
}
