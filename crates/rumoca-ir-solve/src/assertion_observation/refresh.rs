//! A successful exact refresh can discharge a subsequent observation of the
//! same error-only call. This receipt covers one refresh and retains no
//! dynamic model values beyond the successful evaluation.

use crate::{
    LinearOp, Reg, RegisterVersionProgram, SolveAssertionLevel, SolveEventAction,
    SolveEventActionKind, SolveModel, SolvePureCallSite, StagedRefreshStep, TensorInputKind,
    UnaryOp,
};

/// Individual public error-action programs already checked by the exact
/// algebraic assignments at the same parameter coordinates.
#[derive(Debug)]
pub(crate) struct RefreshAssertionDischarge {
    programs: Vec<usize>,
    requires_direct_completion: bool,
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
        {
            return None;
        }

        let actions = &events.action_conditions;
        let mut candidates = actions
            .programs()
            .iter()
            .enumerate()
            .filter_map(|(index, program)| {
                let observation = observation_invocation(program)?;
                let outputs = actions.program_output_ordinals(index)?;
                (table.matches_site(observation.site)
                    && !outputs.is_empty()
                    && observation.site.outputs().iter().all(|output| {
                        output.assertion_level() != Some(SolveAssertionLevel::Warning)
                    })
                    && outputs.into_iter().all(|ordinal| {
                        actions
                            .output_index_at(ordinal)
                            .and_then(|output| events.actions.get(output))
                            .is_some_and(|action| public_error_action(action, observation.site))
                    }))
                .then_some((index, observation))
            })
            .collect::<Vec<_>>();
        if candidates.is_empty() {
            return None;
        }

        // Each exact assignment only commits solver Y whereas the admitted
        // input coordinates are all P. Parameter refresh precedes the steps,
        // and no projected block can run between them.
        let owners = &continuous.refresh_owners;
        let plan = owners.algebraic();
        let steps = owners
            .staged_refresh_steps(
                plan,
                plan.stage_schedule(&model.artifacts.continuous.structural),
            )
            .ok()?;
        let mut programs = Vec::new();
        for step in steps {
            let StagedRefreshStep::Assignments(schedule) = step else {
                return None;
            };
            let shared = schedule
                .shared_segments(&continuous.implicit_rhs, owners)
                .ok()?;
            for segment in shared.segments().segments() {
                record_discharged(segment.ops(), &mut candidates, &mut programs);
            }
        }
        programs.sort_unstable();
        (!programs.is_empty()).then_some(Self {
            programs,
            requires_direct_completion: !plan.causal_solution_certified,
        })
    }

    pub(crate) fn programs(&self) -> &[usize] {
        &self.programs
    }

    pub(crate) fn requires_direct_completion(&self) -> bool {
        self.requires_direct_completion
    }
}

fn public_error_action(action: &SolveEventAction, site: &SolvePureCallSite) -> bool {
    action.clock_owner.is_none()
        && action.kind == SolveEventActionKind::Assert
        && action
            .assertion_projection
            .as_ref()
            .is_some_and(|projection| projection.site() == site)
}

fn record_discharged(
    operations: &[LinearOp],
    candidates: &mut Vec<(usize, Invocation<'_>)>,
    programs: &mut Vec<usize>,
) {
    candidates.retain(|(index, observation)| {
        let covered = contains_value_invocation(operations, observation);
        if covered {
            programs.push(*index);
        }
        !covered
    });
}

#[derive(Debug, PartialEq, Eq)]
enum Argument {
    Parameters { start: usize, count: usize },
    Literals(Box<[u64]>),
}

#[derive(PartialEq, Eq)]
pub(super) struct Invocation<'a> {
    site: &'a SolvePureCallSite,
    arguments: Vec<Argument>,
}

pub(super) fn observation_invocation(operations: &[LinearOp]) -> Option<Invocation<'_>> {
    let mut invocation = None;
    for (index, operation) in operations.iter().enumerate() {
        let (starts, site) = match operation {
            LinearOp::PureCallObservation {
                input_starts, site, ..
            } => (input_starts, site.value_site()),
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
    let arguments = arguments(operations, &versions, index, starts, site)?;
    Some(Invocation { site, arguments })
}

fn contains_value_invocation(operations: &[LinearOp], observation: &Invocation<'_>) -> bool {
    let mut versions = None;
    operations.iter().enumerate().any(|(index, op)| {
        let LinearOp::PureCall {
            input_starts, site, ..
        } = op
        else {
            return false;
        };
        site == observation.site
            && versions
                .get_or_insert_with(|| RegisterVersionProgram::derive(operations))
                .as_ref()
                .and_then(|flow| arguments(operations, flow, index, input_starts, site))
                .is_some_and(|value| value == observation.arguments)
    })
}

fn arguments(
    operations: &[LinearOp],
    versions: &RegisterVersionProgram,
    index: usize,
    starts: &[Reg],
    site: &SolvePureCallSite,
) -> Option<Vec<Argument>> {
    if starts.len() != site.inputs().len() {
        return None;
    }
    starts
        .iter()
        .zip(site.inputs())
        .map(|(&start, ty)| {
            direct_argument(
                operations,
                versions,
                index,
                start,
                ty.scalar_count() as usize,
            )
        })
        .collect()
}

fn direct_argument(
    operations: &[LinearOp],
    versions: &RegisterVersionProgram,
    call: usize,
    start: Reg,
    count: usize,
) -> Option<Argument> {
    let start = start as usize;
    let range = start..start.checked_add(count)?;
    let pieces = versions.operations()[call]
        .operands()
        .iter()
        .filter(|piece| piece.selection() == (start, 1));
    let first = pieces.clone().next()?;
    if first.registers() == range {
        let parameter = match operations[first.producer()] {
            LinearOp::LoadP { index, .. } if count == 1 => Some(index),
            _ => first.tensor_parameter_start(operations),
        };
        if let Some(start) = parameter {
            return Some(Argument::Parameters { start, count });
        }
    }
    // Each element must already be an explicit literal definition. Never
    // expand a compact tensor producer to establish invocation equality.
    let mut literals = Vec::new();
    for (piece, register) in pieces.zip(range) {
        let LinearOp::Const { dst, value } = operations[piece.producer()] else {
            return None;
        };
        if piece.registers() != (register..register + 1) || dst as usize != register {
            return None;
        }
        literals.push(value.to_bits());
    }
    (literals.len() == count).then(|| Argument::Literals(literals.into_boxed_slice()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::BinaryOp;

    #[test]
    fn adjacent_arguments_keep_distinct_parameters_in_one_load() {
        let mut row = vec![
            LinearOp::TensorLoad {
                dst_start: 2,
                input: TensorInputKind::P,
                input_start: 17,
                count: 4,
                lanes: 1,
                seed_start: None,
            },
            LinearOp::TensorBinary {
                dst_start: 6,
                op: BinaryOp::Add,
                lhs_start: 2,
                rhs_start: 4,
                count: 2,
                lhs_stride: 1,
                rhs_stride: 1,
                lanes: 1,
            },
        ];
        let proof = RegisterVersionProgram::derive(&row).unwrap();
        let first = Some(Argument::Parameters {
            start: 17,
            count: 2,
        });
        assert_eq!(direct_argument(&row, &proof, 1, 2, 2), first);
        assert_eq!(
            direct_argument(&row, &proof, 1, 4, 2),
            Some(Argument::Parameters {
                start: 19,
                count: 2
            })
        );
        row.insert(1, LinearOp::LoadP { dst: 5, index: 42 });
        let proof = RegisterVersionProgram::derive(&row).unwrap();
        assert_eq!(direct_argument(&row, &proof, 2, 2, 2), first);
        assert!(direct_argument(&row, &proof, 2, 4, 2).is_none());
    }

    #[test]
    fn literal_tensor_argument_uses_every_latest_definition_in_order() {
        let mut row = vec![
            LinearOp::Const {
                dst: 0,
                value: -0.0,
            },
            LinearOp::Const {
                dst: 1,
                value: 15.0,
            },
            LinearOp::Const { dst: 1, value: 2.0 },
            LinearOp::TensorBinary {
                dst_start: 2,
                op: BinaryOp::Add,
                lhs_start: 0,
                rhs_start: 0,
                count: 2,
                lhs_stride: 1,
                rhs_stride: 1,
                lanes: 1,
            },
        ];
        let proof = RegisterVersionProgram::derive(&row).unwrap();
        assert_eq!(
            direct_argument(&row, &proof, 3, 0, 2),
            Some(Argument::Literals(Box::new([
                (-0.0_f64).to_bits(),
                2.0_f64.to_bits()
            ])))
        );
        row[2] = LinearOp::LoadP { dst: 1, index: 0 };
        let proof = RegisterVersionProgram::derive(&row).unwrap();
        assert!(direct_argument(&row, &proof, 3, 0, 2).is_none());
    }
}
