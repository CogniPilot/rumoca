//! Check numeric event-buffer ownership independently of source lowering.

use super::*;
use std::collections::BTreeMap;

mod activation;
mod structured;

type Outputs<'a> = BTreeMap<usize, (&'a [LinearOp], usize, usize)>;

pub(crate) fn validate(problem: &SolveProblem) -> Result<(), SolveProblemShapeContractError> {
    let discrete = &problem.discrete;
    if !discrete
        .row_roles
        .iter()
        .any(|role| matches!(role, DiscreteRowRole::QuotientMemory { .. }))
    {
        return structured::validate(problem);
    }
    let programs = outputs(&discrete.rhs);
    let roots = outputs(&problem.events.root_conditions);
    let initialization = outputs(problem.initialization.update_rhs());
    let target_counts = parameter_target_counts(&discrete.update_targets);
    let initial_targets = initial_parameter_owners(problem.initialization.update_targets());
    let reserved = reserved_parameters(problem);
    let storage = ProducerStorage::new(&problem.solve_layout);
    let mut owned_roots = BTreeSet::new();
    for (row, role) in discrete.row_roles.iter().enumerate() {
        let DiscreteRowRole::QuotientMemory { step, root_index } = *role else {
            continue;
        };
        let target = discrete.update_targets[row];
        let ScalarSlot::P { index, .. } = target else {
            return Err(event_iteration_contract(
                row,
                "quotient memory is not P-backed",
            ));
        };
        if !matches!(step, UnaryOp::Floor | UnaryOp::Trunc)
            || storage
                .variable(target)
                .map_err(|detail| event_iteration_contract(row, detail))?
                .is_some()
            || reserved.contains(&index)
            || target_counts.get(&index) != Some(&1)
            || !owned_roots.insert(root_index)
            || discrete.clock_owners[row].is_some()
            || discrete.pre_modes[row] != DiscreteEventPreMode::FollowCurrent
            || discrete.observation_refresh[row]
        {
            return Err(event_iteration_contract(
                row,
                "quotient memory has no exclusive numeric event owner",
            ));
        }
        let program = single_output(&programs, row).ok_or_else(|| {
            event_iteration_contract(row, "quotient memory has no single-output program")
        })?;
        validate_root(row, step, root_index, index, program, &roots)?;
        let Some(Some(initial_row)) = initial_targets.get(&index) else {
            return Err(event_iteration_contract(
                row,
                "quotient memory has no unique initialization owner",
            ));
        };
        if single_output(&initialization, *initial_row) != Some(program) {
            return Err(event_iteration_contract(
                row,
                "quotient memory initialization does not match its event producer",
            ));
        }
    }
    structured::validate(problem)
}

fn validate_root(
    row: usize,
    step: UnaryOp,
    root: usize,
    target: usize,
    program: &[LinearOp],
    roots: &Outputs<'_>,
) -> Result<(), SolveProblemShapeContractError> {
    let expected = activation::indicator(row, step, program, target, None)?;
    let Some(&(found, output, _)) = roots.get(&root) else {
        return Err(event_iteration_contract(
            row,
            "quotient memory has no live root owner",
        ));
    };
    crate::linear_op::check_same_output(&expected, 0, found, output).map_err(|_| {
        event_iteration_contract(
            row,
            "quotient root does not monitor its producer's exact live ratio",
        )
    })
}

/// The signed Solve indicator of a checked quotient owner, in the order the
/// lowering issues it: `sign * |sin(pi * ratio)|`, where `sign` is +1 when the
/// owner's step (floor or trunc) of the exact ratio is odd and -1 when even.
///
/// Away from the integers this has the sign of `0 - sin(pi * ratio)`. At an
/// integer, the sine in doubles is a few ulps off zero with the sign it had
/// before the integer, so its sign cannot say which side of the switch the
/// exact ratio is on; the parity of the step can. A switch the ratio reaches
/// exactly at a point is therefore seen at that point, with the step's exact
/// value there (MLS §3.7.2, §8.5). Trunc does not switch at zero, and neither
/// does this sign.
fn ratio_indicator(prefix: &[LinearOp], ratio: Reg, step: UnaryOp) -> Option<Vec<LinearOp>> {
    let first = Reg::try_from(
        ScalarProgramRegisterFlow::derive(prefix)
            .ok()?
            .register_count(),
    )
    .ok()?;
    ratio_indicator_at(prefix, ratio, first, step)
}

fn ratio_indicator_at(
    prefix: &[LinearOp],
    ratio: Reg,
    first: Reg,
    step: UnaryOp,
) -> Option<Vec<LinearOp>> {
    if !matches!(step, UnaryOp::Floor | UnaryOp::Trunc) {
        return None;
    }
    let mut next = first;
    let mut fresh = || {
        let reg = next;
        next = next.checked_add(1)?;
        Some(reg)
    };
    let mut expected = prefix.to_vec();
    let stepped = fresh()?;
    expected.push(LinearOp::Unary {
        dst: stepped,
        op: step,
        arg: ratio,
    });
    let half = fresh()?;
    expected.push(LinearOp::Const {
        dst: half,
        value: 0.5,
    });
    let halved = fresh()?;
    expected.push(binary(halved, BinaryOp::Mul, stepped, half));
    let floored = fresh()?;
    expected.push(LinearOp::Unary {
        dst: floored,
        op: UnaryOp::Floor,
        arg: halved,
    });
    let two = fresh()?;
    expected.push(LinearOp::Const {
        dst: two,
        value: 2.0,
    });
    let doubled = fresh()?;
    expected.push(binary(doubled, BinaryOp::Mul, two, floored));
    let parity = fresh()?;
    expected.push(binary(parity, BinaryOp::Sub, stepped, doubled));
    let twice_parity = fresh()?;
    expected.push(binary(twice_parity, BinaryOp::Mul, two, parity));
    let one = fresh()?;
    expected.push(LinearOp::Const {
        dst: one,
        value: 1.0,
    });
    let sign = fresh()?;
    expected.push(binary(sign, BinaryOp::Sub, twice_parity, one));
    let pi = fresh()?;
    expected.push(LinearOp::Const {
        dst: pi,
        value: std::f64::consts::PI,
    });
    let phase = fresh()?;
    expected.push(binary(phase, BinaryOp::Mul, pi, ratio));
    let sine = fresh()?;
    expected.push(LinearOp::Unary {
        dst: sine,
        op: UnaryOp::Sin,
        arg: phase,
    });
    let magnitude = fresh()?;
    expected.push(LinearOp::Unary {
        dst: magnitude,
        op: UnaryOp::Abs,
        arg: sine,
    });
    let output = fresh()?;
    expected.push(binary(output, BinaryOp::Mul, sign, magnitude));
    expected.push(LinearOp::StoreOutput { src: output });
    Some(expected)
}

fn binary(dst: Reg, op: BinaryOp, lhs: Reg, rhs: Reg) -> LinearOp {
    LinearOp::Binary { dst, op, lhs, rhs }
}

fn parameter_target_counts(targets: &[ScalarSlot]) -> BTreeMap<usize, usize> {
    let mut counts = BTreeMap::new();
    for target in targets {
        if let ScalarSlot::P { index, .. } = target {
            *counts.entry(*index).or_default() += 1;
        }
    }
    counts
}

fn initial_parameter_owners(targets: &[ScalarSlot]) -> BTreeMap<usize, Option<usize>> {
    let mut owners = BTreeMap::new();
    for (row, target) in targets.iter().enumerate() {
        if let ScalarSlot::P { index, .. } = target {
            owners
                .entry(*index)
                .and_modify(|owner| *owner = None)
                .or_insert(Some(row));
        }
    }
    owners
}

fn reserved_parameters(problem: &SolveProblem) -> BTreeSet<usize> {
    let layout = &problem.solve_layout;
    let discrete = &problem.discrete;
    layout
        .relation_memory_parameter_indices
        .iter()
        .copied()
        .chain(
            problem
                .events
                .condition_memory_parameter_indices
                .iter()
                .copied(),
        )
        .chain(problem.clocks.activation_parameter_indices.iter().copied())
        .chain(
            problem
                .events
                .delays
                .value_parameter_indices
                .iter()
                .copied(),
        )
        .chain(
            layout
                .pre_param_bindings
                .iter()
                .map(|binding| binding.dest_p_index),
        )
        .chain(layout.initial_event_parameter_index)
        .chain(layout.terminal_event_parameter_index)
        .chain(layout.initial_homotopy_parameter_index)
        .chain(
            discrete
                .runtime_assignment_targets
                .iter()
                .chain(&discrete.post_commit_assignment_targets)
                .chain(&discrete.clock_partition_intermediate_targets)
                .filter_map(|target| match target {
                    ScalarSlot::P { index, .. } => Some(*index),
                    _ => None,
                }),
        )
        .collect()
}

fn outputs(block: &ScalarProgramBlock) -> Outputs<'_> {
    block
        .output_bindings()
        .map(|binding| {
            (
                binding.logical_index,
                (
                    block.programs()[binding.program].as_slice(),
                    binding.offset,
                    binding.output_count,
                ),
            )
        })
        .collect()
}

fn single_output<'a>(outputs: &Outputs<'a>, row: usize) -> Option<&'a [LinearOp]> {
    let &(program, offset, count) = outputs.get(&row)?;
    (offset == 0 && count == 1).then_some(program)
}

#[cfg(test)]
mod tests;
