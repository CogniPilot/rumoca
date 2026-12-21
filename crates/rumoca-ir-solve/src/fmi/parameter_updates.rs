//! Parameter binding ownership shared by FMI metadata and C admission.

use super::{FmiCausality, FmiVariable};
use crate::{ScalarSlot, SolveProblem, SolvePureCallTable, SolveVariableStorageRole};

pub(super) fn classify_metadata(problem: &SolveProblem, variables: &mut [FmiVariable]) {
    let owned: std::collections::BTreeSet<_> = problem
        .initialization
        .update_targets()
        .iter()
        .chain(problem.initialization.projection_unknowns())
        .filter_map(|slot| match slot {
            ScalarSlot::P { index, .. } => Some(*index),
            _ => None,
        })
        .collect();
    classify_initialized_coordinates(problem, variables);
    for variable in variables {
        if variable.role() != Some(SolveVariableStorageRole::Parameter) {
            continue;
        }
        let Some(storage) = variable.backing.storage() else {
            continue;
        };
        if (storage.base()..storage.base() + storage.scalar_count()).any(|i| owned.contains(&i)) {
            variable.causality = FmiCausality::CalculatedParameter;
            let binding_owned = problem.initialization.update_targets().iter().any(|slot| {
                matches!(slot, ScalarSlot::P { index, .. }
                    if *index >= storage.base() && *index - storage.base() < storage.scalar_count())
            });
            if binding_owned {
                variable.initial = Some(super::FmiInitial::Calculated);
                variable.start_allowed = false;
            } else {
                variable.initial = Some(super::FmiInitial::Approx);
            }
        } else if variable.causality == FmiCausality::Parameter && variable.evaluable {
            // MLS §4.5, §18.3: a final or `Evaluate = true` parameter keeps
            // parameter variability, but its value is fixed at translation, so
            // the environment may not set it: FMI's non-settable parameter
            // form (FMI 3.0.2 §2.4.7.4).
            variable.causality = FmiCausality::CalculatedParameter;
            variable.initial = Some(super::FmiInitial::Calculated);
            variable.start_allowed = false;
        }
    }
}

/// FMI 2.0.5 §2.2.7 and FMI 3.0.2 §2.4.7: a non-parameter coordinate whose
/// start value the initialization may change is `approx` (a state or other
/// coordinate the initialization projection solves for keeps its start as the
/// guess), and one a discrete equation defines or an initialization update
/// assigns (a start read from a settable parameter, a discrete initial value)
/// is `calculated` (its start is not its value).
fn classify_initialized_coordinates(problem: &SolveProblem, variables: &mut [FmiVariable]) {
    let projected: std::collections::BTreeSet<_> = problem
        .initialization
        .projection_unknowns()
        .iter()
        .filter_map(|slot| match slot {
            ScalarSlot::Y { index, .. } => Some(*index),
            _ => None,
        })
        .collect();
    let discrete = &problem.discrete;
    let defined: std::collections::BTreeSet<_> = discrete
        .update_targets
        .iter()
        .zip(&discrete.row_roles)
        .filter(|(_, role)| **role == crate::DiscreteRowRole::Equation)
        .filter_map(|(slot, _)| match slot {
            ScalarSlot::P { index, .. } => Some(*index),
            _ => None,
        })
        .collect();
    let structured = structured_equation_ranges(problem).collect::<Vec<_>>();
    // A state whose start reads a settable parameter is assigned from it, and
    // so is a discrete value an initial value or such a start defines.
    let assigned: std::collections::BTreeSet<_> = problem
        .initialization
        .update_targets()
        .iter()
        .filter_map(|slot| match slot {
            ScalarSlot::Y { index, .. } => Some(*index),
            _ => None,
        })
        .collect();
    let assigned_discrete: std::collections::BTreeSet<_> = problem
        .initialization
        .update_targets()
        .iter()
        .filter(|slot| is_discrete_value_or_pre(problem, slot))
        .filter_map(|slot| match slot {
            ScalarSlot::P { index, .. } => Some(*index),
            _ => None,
        })
        .collect();
    for variable in variables.iter_mut() {
        let Some(storage) = variable.backing.storage() else {
            continue;
        };
        if matches!(
            variable.role(),
            Some(SolveVariableStorageRole::Parameter | SolveVariableStorageRole::Constant) | None
        ) || variable.causality == FmiCausality::Input
        {
            continue;
        }
        let range = storage.base()..storage.base() + storage.scalar_count();
        let column = storage.column();
        let calculated = match column {
            super::FmiStorageColumn::P => {
                defined.range(range.clone()).next().is_some()
                    || assigned_discrete.range(range.clone()).next().is_some()
                    || structured
                        .iter()
                        .any(|run| range.start < run.end && run.start < range.end)
            }
            super::FmiStorageColumn::Y => range.clone().any(|i| assigned.contains(&i)),
        };
        if calculated {
            variable.initial = Some(super::FmiInitial::Calculated);
            variable.start_allowed = false;
        } else if column == super::FmiStorageColumn::Y
            && variable.initial == Some(super::FmiInitial::Exact)
            && range.clone().any(|i| projected.contains(&i))
        {
            variable.initial = Some(super::FmiInitial::Approx);
        }
    }
}

fn structured_equation_ranges(
    problem: &SolveProblem,
) -> impl Iterator<Item = std::ops::Range<usize>> + '_ {
    let discrete = &problem.discrete;
    discrete.event_iteration_plan.runs.iter().filter_map(|run| {
        let crate::EventIterationOwner::StructuredUpdate { update_index } = run.owner else {
            return None;
        };
        let update = discrete.structured_updates.get(update_index)?;
        if update.role != crate::DiscreteRowRole::Equation {
            return None;
        }
        // The checked event run covers the entire structured equation target.
        let storage = problem
            .solve_layout
            .variable_storage_runs
            .get(run.variable)?;
        let ScalarSlot::P { index, .. } = storage.base else {
            return None;
        };
        Some(index..index.checked_add(storage.scalar_count)?)
    })
}

/// MLS §8.5 numeric event memory has an initialization program and a discrete
/// owner. Delegate only a singleton store with the same target and exact RHS.
pub(super) fn is_quotient_seed(problem: &SolveProblem, program: usize) -> bool {
    let init = &problem.initialization;
    let source = init.update_rhs();
    let Some(range) = source.program_output_ordinals(program) else {
        return false;
    };
    if range.len() != 1 {
        return false;
    }
    let Some(target) = source
        .output_index_at(range.start)
        .and_then(|i| init.update_targets().get(i))
    else {
        return false;
    };
    let discrete = &problem.discrete;
    let Some(row) = discrete
        .update_targets
        .iter()
        .zip(&discrete.row_roles)
        .position(|(slot, role)| {
            slot == target && matches!(role, crate::DiscreteRowRole::QuotientMemory { .. })
        })
    else {
        return false;
    };
    let Some(owner) = discrete.rhs.program_index_for_output(row) else {
        return false;
    };
    source.programs()[program] == discrete.rhs.programs()[owner]
}

/// Admit the parameter bindings and return the order the generated component
/// evaluates their programs in, with the number of dependency levels (the
/// repeated sweeps the runtime needs to settle them).
///
/// The runtime applies the bindings as a Jacobi sweep repeated until no value
/// changes (`eval_and_apply_update_rows`), whatever their issued order. Each
/// program is a function of settled parameters and constants alone, so the
/// fixed point assigns every target the value its program computes from the
/// final values of its reads; evaluating the programs once in dependency
/// order computes exactly those values, bit for bit. A binding that reads
/// time, a continuous coordinate, an input, or anything in a cycle is refused.
pub(super) fn validate(
    problem: &SolveProblem,
    calls: &SolvePureCallTable,
    certifies_state_manifold: bool,
) -> Result<(Vec<usize>, usize), &'static str> {
    let init = &problem.initialization;
    validate_projection(problem, certifies_state_manifold)?;
    let mut p = stable_parameters(problem);
    let y = vec![false; problem.layout.y_scalars()];
    // A parameter target is settled once its binding runs; a state target is a
    // start assigned from settled parameters, which no binding reads.
    let mut targets = Vec::with_capacity(init.update_targets().len());
    for slot in init.update_targets() {
        let target = match *slot {
            ScalarSlot::P { index, .. }
                if owns(problem, SolveVariableStorageRole::Parameter, slot) =>
            {
                Some(index)
            }
            ScalarSlot::P { index, .. }
                if problem.discrete.update_targets.contains(slot)
                    || is_discrete_value_or_pre(problem, slot) =>
            {
                Some(index)
            }
            ScalarSlot::Y { .. } if owns(problem, SolveVariableStorageRole::State, slot) => None,
            _ => {
                return Err(
                    "C initialization can only assign parameters, discrete values and state starts",
                );
            }
        };
        targets.push(target);
    }
    for target in targets.iter().flatten() {
        p[*target] = false;
    }
    let programs = init.update_rhs().programs();
    let mut outputs = Vec::with_capacity(programs.len());
    let mut cursor = 0;
    for program in programs {
        let count = crate::ScalarProgramBlock::program_output_count(program);
        let written = init
            .update_rhs()
            .output_indices()
            .get(cursor..cursor + count)
            .ok_or("missing parameter binding output index")?
            .iter()
            .map(|output| targets.get(*output).copied())
            .collect::<Option<Vec<_>>>()
            .ok_or("missing parameter update target")?;
        outputs.push(written.into_iter().flatten().collect());
        cursor += count;
    }
    if cursor != targets.len() {
        return Err("missing parameter binding output");
    }
    // Discrete event-memory starts can depend on inputs supplied in initialization mode.
    // Settle parameter bindings first to preserve their stricter variability contract.
    let (event_rows, parameter_rows): (Vec<_>, Vec<_>) = (0..programs.len()).partition(|i| {
        let written: &Vec<usize> = &outputs[*i];
        !written.is_empty()
            && written.iter().all(|index| {
                problem
                    .discrete
                    .update_targets
                    .iter()
                    .any(|s| matches!(s, ScalarSlot::P { index: d, .. } if d == index))
            })
    });
    use super::static_assertions::scalar_dependencies::{OrderError, dependency_order};
    let explain = |error| match error {
        OrderError::Unsupported => "unsupported parameter binding dependency operation",
        OrderError::Unsettled => "parameter binding depends on unsettled or non-parameter values",
    };
    let (mut order, levels) =
        dependency_order(calls, programs, &parameter_rows, &outputs, &y, &mut p)
            .map_err(explain)?;
    for run in &problem.solve_layout.variable_storage_runs {
        if run.role == SolveVariableStorageRole::ExternalInput
            && let ScalarSlot::P { index, .. } = run.base
        {
            p[index..index + run.scalar_count].fill(true);
        }
    }
    let (seeds, input_starts): (Vec<_>, Vec<_>) = event_rows
        .into_iter()
        .partition(|&i| is_quotient_seed(problem, i));
    let (events, event_levels) =
        dependency_order(calls, programs, &input_starts, &outputs, &y, &mut p).map_err(explain)?;
    order.extend(events);
    order.extend(seeds);
    Ok((order, levels + event_levels))
}

/// Whether `slot` is a discrete coordinate's storage or the `pre` slot that
/// snapshots it (MLS §8.6: an initial value assigns both).
fn is_discrete_value_or_pre(problem: &SolveProblem, slot: &ScalarSlot) -> bool {
    let discrete = |slot: &ScalarSlot| {
        owns(problem, SolveVariableStorageRole::DiscreteReal, slot)
            || owns(problem, SolveVariableStorageRole::DiscreteValue, slot)
    };
    let ScalarSlot::P { index, .. } = *slot else {
        return false;
    };
    discrete(slot)
        || problem
            .solve_layout
            .pre_param_bindings
            .iter()
            .any(|binding| {
                binding.dest_p_index == index
                    && binding.clock_schedule.is_none()
                    && matches!(binding.source, crate::PreParamSource::P { index: source }
                        if discrete(&crate::scalar_slot_p(source)))
            })
}

/// Whether `slot` lies in a storage run of `role`.
fn owns(problem: &SolveProblem, role: SolveVariableStorageRole, slot: &ScalarSlot) -> bool {
    problem
        .solve_layout
        .variable_storage_runs
        .iter()
        .any(|run| {
            run.role == role
                && match (run.base, slot) {
                    (ScalarSlot::P { index: base, .. }, ScalarSlot::P { index, .. })
                    | (ScalarSlot::Y { index: base, .. }, ScalarSlot::Y { index, .. }) => {
                        *index >= base && *index - base < run.scalar_count
                    }
                    _ => false,
                }
        })
}

pub(super) fn stable_parameters(problem: &SolveProblem) -> Vec<bool> {
    let mut p = vec![false; problem.layout.p_scalars()];
    for run in &problem.solve_layout.variable_storage_runs {
        if !matches!(
            run.role,
            SolveVariableStorageRole::Parameter | SolveVariableStorageRole::Constant
        ) {
            continue;
        }
        if let ScalarSlot::P { index, .. } = run.base {
            p[index..index + run.scalar_count].fill(true);
        }
    }
    p
}

/// The initialization projection the C kernel runs: the runtime's
/// `settle_initialization_system` without a homotopy sweep. Its residual
/// rows are evaluated on the settled coordinates (the bindings and the
/// algebraic refresh applied first) when a row role reads a reconstructed
/// algebraic, as the runtime does
/// ([`initial_rows_read_settled_view`]); otherwise on the instance
/// coordinates, with single-row isolation and the forward initial Jacobian,
/// which matches the runtime only when no row reads a continuous algebraic.
///
/// The retained state-manifold rows close the residual as ordinary rows,
/// which the runtime settles with the others; the linked kernel then
/// certifies the settled states on the manifold (`certify_state_manifold`).
/// A target that certifies them (`certifies_state_manifold`: the shared
/// kernel's `rmc_initialize` calling `rmc_certify_state_manifold`) admits
/// them; the FMI C component, which never emits that projection, does not.
///
/// Delays need no history while initializing: `delay(u, ...) = u` (MLS
/// §3.7.2), so the kernel holds each delayed value at its source before every
/// pass and refreshes it after the projection, as the runtime's
/// `refresh_delay_values` does before any history is committed. The history
/// itself belongs to the target that steps the model; the FMI C profile
/// still refuses delays as runtime events.
fn validate_projection(
    problem: &SolveProblem,
    certifies_state_manifold: bool,
) -> Result<(), &'static str> {
    let init = &problem.initialization;
    if init.projection_plan().iterates_discretes {
        return Err("C initialization cannot alternate the projection with held discretes");
    }
    let rows = init
        .residual()
        .len()
        .map_err(|_| "the initialization residual has no checked row count")?;
    if rows == 0 {
        return if init.projection_plan().is_empty() {
            Ok(())
        } else {
            Err("C initialization projects blocks without residual rows")
        };
    }
    if init.manifold_row_count() > 0 && !certifies_state_manifold {
        return Err("C initialization cannot certify retained state-manifold rows");
    }
    if problem
        .solve_layout
        .initial_homotopy_parameter_index
        .is_some()
    {
        return Err("C initialization cannot run the homotopy continuation");
    }
    if !initial_rows_read_settled_view(problem) && !residuals_read_no_algebraic(problem) {
        return Err(
            "C initialization evaluates a row that reads a continuous algebraic only on the settled algebraic refresh, which its row roles do not select",
        );
    }
    if problem.solve_layout.solver_scalar_count() != problem.layout.y_scalars() {
        return Err("C initialization needs the solver coordinates to fill the Y storage");
    }
    Ok(())
}

/// Whether the initialization residual rows are evaluated on the settled
/// view: a row role reads a continuous algebraic the refresh reconstructs
/// (`initial_rows_read_settled_view` of the runtime's initial projection).
/// The C profile admits the other view only when no row reads a continuous
/// algebraic, where the runtime's read cones are empty as well.
pub fn initial_rows_read_settled_view(problem: &SolveProblem) -> bool {
    use crate::{InitializationCoordinateKind, InitializationRowRole};
    problem.initialization.row_roles().iter().any(|role| {
        matches!(
            role,
            InitializationRowRole::UnownedCoordinate(InitializationCoordinateKind::Algebraic)
                | InitializationRowRole::SolvedThroughAlgebraicRefresh
                | InitializationRowRole::SurplusAlgebraicCheck
        )
    })
}

/// Whether no initialization residual row reads a continuous algebraic (a
/// solver coordinate past the states), so its value on the instance
/// coordinates is the one the runtime evaluates. A tensor node is read
/// through the rows it expands to: an elementwise map loads each coordinate
/// of its base row, moved by its strides over the domain.
fn residuals_read_no_algebraic(problem: &SolveProblem) -> bool {
    let state_count = problem.solve_layout.state_scalar_count();
    let reads = |ops: &[crate::LinearOp]| reads_algebraic(ops, state_count);
    problem
        .initialization
        .residual()
        .nodes
        .iter()
        .all(|node| match node {
            crate::ComputeNode::ScalarPrograms(block) => {
                block.programs().iter().all(|program| !reads(program))
            }
            crate::ComputeNode::MatMul {
                lhs_ops, rhs_ops, ..
            } => !reads(lhs_ops) && !reads(rhs_ops),
            crate::ComputeNode::LinSolve { setup_ops, .. } => !reads(setup_ops),
            crate::ComputeNode::Map {
                domain,
                base_ops,
                load_strides,
                ..
            }
            | crate::ComputeNode::AffineStencil {
                domain,
                base_ops,
                load_strides,
                ..
            } => {
                !reads(base_ops)
                    && !strided_loads_reach(domain, base_ops, load_strides, state_count)
            }
        })
}

/// Whether a strided `LoadY` of an elementwise node loads a solver
/// coordinate at or past `state_count` at some point of `domain`. A domain
/// or an address that cannot be bounded counts as reaching it.
fn strided_loads_reach(
    domain: &crate::StructuredIndexDomain,
    base_ops: &[crate::LinearOp],
    load_strides: &[crate::AffineStencilLoadStride],
    state_count: usize,
) -> bool {
    let Ok(extents) = domain.extents() else {
        return true;
    };
    load_strides.iter().any(|load| {
        let Some(crate::LinearOp::LoadY { index, .. }) = base_ops.get(load.op_position) else {
            return false;
        };
        // The furthest coordinate the load reaches: each stride that moves it
        // up, over the whole extent of its dimension.
        let furthest = load.terms.iter().try_fold(*index, |furthest, term| {
            let steps = extents.get(term.dimension)?.saturating_sub(1);
            match usize::try_from(term.stride) {
                Ok(stride) => furthest.checked_add(stride.checked_mul(steps)?),
                Err(_) => Some(furthest),
            }
        });
        furthest.is_none_or(|furthest| furthest >= state_count)
    })
}

/// Whether `ops` (nested regions included) loads a solver coordinate at or
/// past `state_count`.
fn reads_algebraic(ops: &[crate::LinearOp], state_count: usize) -> bool {
    struct Reads {
        state_count: usize,
        found: bool,
    }
    impl crate::visitor::SolveVisitor for Reads {
        type Error = std::convert::Infallible;

        fn visit_linear_op(
            &mut self,
            _kind: crate::visitor::LinearOpSliceKind,
            _index: usize,
            op: &crate::LinearOp,
        ) -> Result<(), Self::Error> {
            self.found |= match op {
                crate::LinearOp::LoadY { index, .. } => *index >= self.state_count,
                crate::LinearOp::TensorLoad {
                    input: crate::TensorInputKind::Y,
                    input_start,
                    count,
                    ..
                } => input_start.saturating_add(*count) > self.state_count,
                _ => false,
            };
            Ok(())
        }
    }
    let mut reads = Reads {
        state_count,
        found: false,
    };
    let kind = crate::visitor::LinearOpSliceKind::ScalarProgram {
        program_index: 0,
        span: None,
    };
    let Ok(()) = crate::visitor::walk_linear_op_slice(&mut reads, kind, ops);
    reads.found
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::LinearOp;

    #[test]
    fn an_algebraic_read_is_found_through_scalar_and_tensor_loads() {
        assert!(!reads_algebraic(
            &[
                LinearOp::LoadY { dst: 0, index: 1 },
                LinearOp::StoreOutput { src: 0 }
            ],
            2
        ));
        assert!(reads_algebraic(
            &[
                LinearOp::LoadY { dst: 0, index: 2 },
                LinearOp::StoreOutput { src: 0 }
            ],
            2
        ));
        assert!(!reads_algebraic(
            &[
                LinearOp::LoadP { dst: 0, index: 7 },
                LinearOp::StoreOutput { src: 0 }
            ],
            0
        ));
    }

    /// A map over three points whose load starts at coordinate 0 and moves
    /// one coordinate a point reads coordinates 0 to 2: states alone when
    /// there are three states, an algebraic when there are two.
    #[test]
    fn a_strided_load_is_followed_to_the_furthest_point_of_its_domain() {
        let domain = crate::StructuredIndexDomain {
            binders: vec![rumoca_core::StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper: 3,
                step: 1,
            }],
        };
        let base_ops = [
            LinearOp::LoadY { dst: 0, index: 0 },
            LinearOp::StoreOutput { src: 0 },
        ];
        let strides = |stride| {
            [crate::AffineStencilLoadStride {
                op_position: 0,
                terms: vec![crate::AffineStencilIndexStrideTerm {
                    dimension: 0,
                    stride,
                }],
            }]
        };
        assert!(!strided_loads_reach(&domain, &base_ops, &strides(1), 3));
        assert!(strided_loads_reach(&domain, &base_ops, &strides(1), 2));
        assert!(!strided_loads_reach(&domain, &base_ops, &strides(-1), 1));
        assert!(!strided_loads_reach(&domain, &base_ops, &[], 1));
    }
}
