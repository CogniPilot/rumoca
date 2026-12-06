//! A successful exact refresh can discharge a subsequent observation of the
//! same error-only call. This receipt covers one refresh and retains no
//! dynamic model values beyond the successful evaluation.

use crate::{
    LinearOp, Reg, RegisterVersionProgram, SolveAssertionLevel, SolveEventActionKind, SolveModel,
    SolvePureCallSite, StagedRefreshStep, TensorInputKind, UnaryOp,
};

/// All ordinary error actions are already checked by a successful exact
/// algebraic refresh at the same parameter coordinates.
#[derive(Debug)]
pub(crate) struct RefreshAssertionDischarge {
    _checked: (),
}

impl RefreshAssertionDischarge {
    #[must_use]
    pub(crate) fn derive(model: &SolveModel) -> Option<Self> {
        let problem = &model.problem;
        let continuous = &problem.continuous;
        let events = &problem.events;
        let table = &model.pure_calls;
        if continuous
            .reduced_chart_set
            .charts
            .iter()
            .any(|chart| chart.plan.is_some())
            || events.actions.is_empty()
            || events.actions.iter().any(|action| {
                action.clock_owner.is_some() || action.kind != SolveEventActionKind::Assert
            })
        {
            return None;
        }

        let [action_program] = events.action_conditions.programs() else {
            return None;
        };
        let observation = invocation(action_program, true)?;
        if !table.matches_site(observation.site)
            || observation
                .site
                .outputs()
                .iter()
                .any(|output| output.assertion_level() == Some(SolveAssertionLevel::Warning))
            || events.actions.iter().any(|action| {
                action
                    .assertion_projection
                    .as_ref()
                    .is_none_or(|projection| projection.site() != observation.site)
            })
        {
            return None;
        }

        // No residual fallback can complete this refresh without the call.
        // Each exact assignment only commits solver Y whereas the admitted
        // input coordinates are all P. Parameter refresh precedes the steps.
        let owners = &continuous.refresh_owners;
        let plan = owners.algebraic();
        if !plan.causal_solution_certified {
            return None;
        }
        let steps = owners
            .staged_refresh_steps(
                plan,
                plan.stage_schedule(&model.artifacts.continuous.structural),
            )
            .ok()?;
        let [StagedRefreshStep::Assignments(schedule)] = steps.as_slice() else {
            return None;
        };
        let shared = schedule
            .shared_segments(&continuous.implicit_rhs, owners)
            .ok()?;
        let [segment] = shared.segments().segments() else {
            return None;
        };
        let value = invocation(segment.ops(), false)?;
        (table.matches_site(value.site)
            && value.site == observation.site
            && value.arguments == observation.arguments)
            .then_some(Self { _checked: () })
    }
}

#[derive(Debug, PartialEq, Eq)]
enum Argument {
    Parameters { start: usize, count: usize },
    Literal(u64),
}

struct Invocation<'a> {
    site: &'a SolvePureCallSite,
    arguments: Vec<Argument>,
}

fn invocation(operations: &[LinearOp], observe: bool) -> Option<Invocation<'_>> {
    let mut invocation = None;
    for (index, operation) in operations.iter().enumerate() {
        let (starts, site) = match operation {
            LinearOp::PureCallObservation {
                input_starts, site, ..
            } if observe => (input_starts, site.value_site()),
            LinearOp::PureCall {
                input_starts, site, ..
            } if !observe => (input_starts, site),
            LinearOp::LoadP { .. }
            | LinearOp::Const { .. }
            | LinearOp::TensorLoad {
                input: TensorInputKind::P,
                lanes: 1,
                seed_start: None,
                ..
            }
            | LinearOp::StoreOutput { .. }
            | LinearOp::StoreOutputRange { .. }
            | LinearOp::Compare { .. }
            | LinearOp::Select { .. }
            | LinearOp::Unary {
                op: UnaryOp::Not, ..
            } => continue,
            _ => return None,
        };
        if invocation.replace((index, starts, site)).is_some() {
            return None;
        }
    }
    let (index, starts, site) = invocation?;
    let versions = RegisterVersionProgram::derive(operations)?;
    let arguments = starts
        .iter()
        .zip(site.inputs())
        .map(|(&start, ty)| {
            direct_argument(
                operations,
                &versions,
                index,
                start,
                ty.scalar_count() as usize,
            )
        })
        .collect::<Option<Vec<_>>>()?;
    Some(Invocation { site, arguments })
}

fn direct_argument(
    operations: &[LinearOp],
    versions: &RegisterVersionProgram,
    call: usize,
    start: Reg,
    count: usize,
) -> Option<Argument> {
    let start = start as usize;
    let version = versions.operations()[call]
        .operands()
        .iter()
        .find(|piece| {
            piece.selection() == (start, 1) && piece.registers() == (start..start + count)
        })?;
    match operations[version.producer()] {
        LinearOp::LoadP { index, .. } if count == 1 => Some(Argument::Parameters {
            start: index,
            count,
        }),
        LinearOp::TensorLoad {
            input: TensorInputKind::P,
            input_start,
            count: width,
            lanes: 1,
            seed_start: None,
            ..
        } if width == count => Some(Argument::Parameters {
            start: input_start,
            count,
        }),
        LinearOp::Const { value, .. } if count == 1 => Some(Argument::Literal(value.to_bits())),
        _ => None,
    }
}
