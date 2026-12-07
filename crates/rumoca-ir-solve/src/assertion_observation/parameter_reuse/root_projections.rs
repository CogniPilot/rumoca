//! A root derived only from the successful predicates of the same invocation.

use serde::Serialize;

use crate::{LinearOp, Reg, SolveModel, UnaryOp, parameter_reads::parameter_read_range};

use super::{
    super::refresh::observation_invocation, ParameterAssertionRead, merge_parameter_reads,
};

#[derive(Debug, Serialize)]
pub(super) struct ParameterAssertionRoot {
    program: usize,
    action_program: usize,
    outputs: Vec<RootOutput>,
    #[serde(skip)]
    values: Vec<f64>,
}

#[derive(Debug, Serialize)]
struct RootOutput {
    index: usize,
    bits: u64,
}

impl ParameterAssertionRoot {
    pub(super) const fn program(&self) -> usize {
        self.program
    }

    pub(super) const fn action_program(&self) -> usize {
        self.action_program
    }

    pub(super) fn output_values(&self) -> &[f64] {
        &self.values
    }
}

pub(super) fn derive(
    model: &SolveModel,
    candidates: &[ParameterAssertionRead],
) -> Vec<ParameterAssertionRoot> {
    if candidates.is_empty() {
        return Vec::new();
    }
    let events = &model.problem.events;
    let roots = &events.root_conditions;
    let actions = &events.action_conditions;
    let invocations = candidates
        .iter()
        .filter_map(|action| {
            observation_invocation(&actions.programs()[action.program])
                .map(|invocation| (action, invocation))
        })
        .collect::<Vec<_>>();
    roots
        .programs()
        .iter()
        .enumerate()
        .filter_map(|(program, ops)| {
            let invocation = observation_invocation(ops)?;
            let reads =
                merge_parameter_reads(ops.iter().filter_map(parameter_read_range).collect());
            let (action, _) = invocations.iter().find(|(action, source)| {
                *source == invocation
                    && action
                        .runs
                        .iter()
                        .map(|run| run.parameters())
                        .eq(reads.iter().cloned())
            })?;
            let values = successful_root_values(ops, roots.program_register_count(program)?)?;
            let ordinals = roots.program_output_ordinals(program)?;
            if ordinals.len() != values.len() || values.is_empty() {
                return None;
            }
            let outputs = ordinals
                .zip(&values)
                .map(|(ordinal, value)| {
                    Some(RootOutput {
                        index: roots.output_index_at(ordinal)?,
                        bits: value.to_bits(),
                    })
                })
                .collect::<Option<Vec<_>>>()?;
            Some(ParameterAssertionRoot {
                program,
                action_program: action.program,
                outputs,
                values,
            })
        })
        .collect()
}

/// Only the projection is evaluated here. An actual parameter load remains
/// unknown, even if its translation-time start is available. The observation
/// contributes exactly true predicates, which is what the receipt established.
fn successful_root_values(ops: &[LinearOp], register_count: usize) -> Option<Vec<f64>> {
    let mut registers = vec![None; register_count];
    let mut outputs = Vec::new();
    for operation in ops {
        let read = |reg: Reg| registers[reg as usize];
        match *operation {
            LinearOp::LoadP { dst, .. } => registers[dst as usize] = None,
            LinearOp::TensorLoad {
                dst_start, count, ..
            } => {
                registers[dst_start as usize..dst_start as usize + count].fill(None);
            }
            LinearOp::PureCallObservation {
                dst_start,
                ref site,
                ..
            } => {
                let end = dst_start as usize + site.output_scalar_count();
                registers[dst_start as usize..end].fill(Some(1.0));
            }
            LinearOp::Const { dst, value } => registers[dst as usize] = Some(value),
            LinearOp::Unary {
                dst,
                op: UnaryOp::Not,
                arg,
            } => {
                registers[dst as usize] =
                    read(arg).map(|value| if value == 0.0 { 1.0 } else { 0.0 });
            }
            LinearOp::Select {
                dst,
                cond,
                if_true,
                if_false,
            } => {
                registers[dst as usize] = read(cond)
                    .and_then(|value| read(if value != 0.0 { if_true } else { if_false }));
            }
            LinearOp::Compare { dst, op, lhs, rhs } => {
                registers[dst as usize] = read(lhs)
                    .zip(read(rhs))
                    .map(|(lhs, rhs)| op.compare_as_f64(lhs, rhs));
            }
            LinearOp::StoreOutput { src } => outputs.push(read(src)?),
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => {
                for index in 0..count {
                    outputs.push(registers[start as usize + index * stride]?);
                }
            }
            _ => return None,
        }
    }
    outputs
        .iter()
        .all(|value| value.is_finite())
        .then_some(outputs)
}
