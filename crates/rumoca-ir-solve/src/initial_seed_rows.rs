//! Rows that initialization seeds before its first algebraic
//! refresh.
//!
//! MLS 3.7 §8.6: every equation holds at the initial instant. A discrete
//! equation whose value the initial parameters and inputs fix must hold before
//! a continuous row reads its target. That includes a chain through a parameter
//! binding evaluated at initialization. Solve IR issues the seed rows in one
//! dependency order for the solver and generated C. Rows that read a continuous
//! coordinate, a `pre` or relation memory, or an unresolved value keep their
//! ordinary place in initialization or event iteration.
use std::collections::BTreeSet;

use serde::Serialize;

use crate::{
    DiscreteRowRole, LinearOp, PeriodicClockId, PreParamBinding, PreParamSource,
    ScalarProgramBlock, ScalarSlot, SolveProblem, SolveVariableStorageRole,
    SolveVariableStorageRun, TensorInputKind,
};

/// One row the initialization seeds, with the program and output that
/// produce it, in the order the rows must be applied.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct InitialSeedRow {
    pub source: InitialSeedSource,
    pub row: usize,
    pub program: usize,
    pub output: usize,
    /// The row's parameter target.
    pub target: usize,
    /// The `pre` slot of the target, which initialization keeps at the
    /// declaration start: the initial event pass publishes the row.
    pub pre_slot: Option<usize>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
/// The scalar program block that owns an initial seed row.
pub enum InitialSeedSource {
    InitializationUpdate,
    DiscreteEquation,
}

impl SolveProblem {
    /// Rows needed to seed unclocked discrete equations from known initial data.
    pub fn initial_seed_rows(&self) -> Vec<InitialSeedRow> {
        self.initial_seed_rows_after_copies(std::iter::empty())
    }

    /// The caller has published the checked initial parameter copies.
    pub(crate) fn initial_seed_rows_after_copies(
        &self,
        copied_slots: impl Iterator<Item = usize>,
    ) -> Vec<InitialSeedRow> {
        let discrete = &self.discrete;
        let discrete_seeds: Vec<_> = discrete_candidates(
            &discrete.rhs,
            &discrete.update_targets,
            &discrete.row_roles,
            &discrete.clock_owners,
        )
        .collect();
        if discrete_seeds.is_empty() {
            return Vec::new();
        }
        let discrete_targets: BTreeSet<_> = discrete
            .update_targets
            .iter()
            .filter_map(|slot| match slot {
                ScalarSlot::P { index, .. } => Some(*index),
                _ => None,
            })
            .collect();
        let initialization = &self.initialization;
        let binding_slots = declared_p_slots(
            &self.solve_layout.variable_storage_runs,
            &[SolveVariableStorageRole::Parameter],
        );
        let mut candidates: Vec<_> = initialization
            .update_targets()
            .iter()
            .enumerate()
            .filter_map(|(row, &target)| {
                // Initial algorithms and event memory also have P update targets.
                // Only declaration bindings may be reapplied at a probed point.
                if !matches!(target, ScalarSlot::P { index, .. } if binding_slots.contains(&index))
                {
                    return None;
                }
                SeedCandidate::new(
                    initialization.update_rhs(),
                    row,
                    target,
                    InitialSeedSource::InitializationUpdate,
                )
            })
            .filter(|candidate| !discrete_targets.contains(&candidate.seed.target))
            .collect();
        candidates.extend(discrete_seeds);
        let mut fixed = fixed_parameter_slots(
            &self.solve_layout.variable_storage_runs,
            initialization
                .update_targets()
                .iter()
                .chain(initialization.projection_unknowns())
                .chain(initialization.row_targets().iter().flatten()),
        );
        fixed.extend(copied_slots);
        order_initial_seeds(candidates, &fixed, &self.solve_layout.pre_param_bindings)
    }
}

fn declared_p_slots(
    runs: &[SolveVariableStorageRun],
    roles: &[SolveVariableStorageRole],
) -> BTreeSet<usize> {
    let mut slots = BTreeSet::new();
    for run in runs {
        if let ScalarSlot::P { index, .. } = run.base
            && roles.contains(&run.role)
        {
            slots.extend(index..index.saturating_add(run.scalar_count));
        }
    }
    slots
}

/// The parameter slots whose values are known before initialization runs:
/// declared parameters, constants and external inputs, less any slot the
/// initialization system itself solves or updates (a `fixed = false`
/// parameter, or one with an initialization update). `pre` slots, relation
/// and condition memories and discrete values have other storage roles.
fn fixed_parameter_slots<'a>(
    runs: &[SolveVariableStorageRun],
    solved: impl Iterator<Item = &'a ScalarSlot>,
) -> BTreeSet<usize> {
    use SolveVariableStorageRole::{Constant, ExternalInput, Parameter};
    let mut fixed = declared_p_slots(runs, &[Parameter, Constant, ExternalInput]);
    for slot in solved {
        if let ScalarSlot::P { index, .. } = slot {
            fixed.remove(index);
        }
    }
    fixed
}

/// The parameter slots a program reads, or `None` when it reads anything else
/// (a continuous coordinate, a fold, a table) or uses an operation other than
/// plain scalar arithmetic or a pure call. A pure call reads only its input
/// registers, which the program's own loads fill, so it adds no slot
/// (`i = pick(2.5)` is fixed exactly as `k2 = k` is).
fn parameter_reads(program: &[LinearOp]) -> Option<BTreeSet<usize>> {
    let mut reads = BTreeSet::new();
    for op in program {
        match op {
            LinearOp::LoadP { .. } | LinearOp::TensorLoad { .. } => {
                let run = op.storage_run()?;
                if run.input != TensorInputKind::P || run.registers.is_none() {
                    return None;
                }
                reads.extend(run.first..run.first.saturating_add(run.count));
            }
            LinearOp::LoadIndexedP { base, count, .. } => {
                reads.extend(*base..base.saturating_add(*count));
            }
            LinearOp::Const { .. }
            | LinearOp::LoadTime { .. }
            | LinearOp::Move { .. }
            | LinearOp::Unary { .. }
            | LinearOp::Binary { .. }
            | LinearOp::Compare { .. }
            | LinearOp::Select { .. }
            | LinearOp::PureCall { .. }
            | LinearOp::StoreOutput { .. } => {}
            _ => return None,
        }
    }
    Some(reads)
}

struct SeedCandidate {
    seed: InitialSeedRow,
    reads: BTreeSet<usize>,
}

impl SeedCandidate {
    fn new(
        rhs: &ScalarProgramBlock,
        row: usize,
        target: ScalarSlot,
        source: InitialSeedSource,
    ) -> Option<Self> {
        let ScalarSlot::P { index: target, .. } = target else {
            return None;
        };
        let (program, output) = rhs.output_position(row)?;
        let reads = rhs.program(program).and_then(parameter_reads)?;
        if reads.contains(&target) {
            return None;
        }
        Some(Self {
            seed: InitialSeedRow {
                source,
                row,
                program,
                output,
                target,
                pre_slot: None,
            },
            reads,
        })
    }
}

fn discrete_candidates<'a>(
    rhs: &'a ScalarProgramBlock,
    targets: &'a [ScalarSlot],
    roles: &'a [DiscreteRowRole],
    clock_owners: &'a [Option<PeriodicClockId>],
) -> impl Iterator<Item = SeedCandidate> + 'a {
    targets
        .iter()
        .enumerate()
        .filter_map(move |(row, &target)| {
            if !matches!(roles.get(row), Some(DiscreteRowRole::Equation))
                || !matches!(clock_owners.get(row), Some(None))
            {
                return None;
            }
            SeedCandidate::new(rhs, row, target, InitialSeedSource::DiscreteEquation)
        })
}

fn order_initial_seeds(
    mut candidates: Vec<SeedCandidate>,
    fixed: &BTreeSet<usize>,
    pre_bindings: &[PreParamBinding],
) -> Vec<InitialSeedRow> {
    // A row joins once every slot it reads is fixed or seeded by an earlier
    // row, so the order of admission is a dependency order; a cycle never
    // joins and stays in the event iteration.
    let mut known = fixed.clone();
    let mut seeded = Vec::new();
    loop {
        let mut admitted = false;
        candidates.retain_mut(|candidate| {
            if !candidate.reads.is_subset(&known) {
                return true;
            }
            let target = candidate.seed.target;
            let mut seed = candidate.seed;
            if seed.source == InitialSeedSource::DiscreteEquation {
                seed.pre_slot = pre_bindings
                    .iter()
                    .find(|binding| matches!(binding.source, PreParamSource::P { index } if index == target))
                    .map(|binding| binding.dest_p_index);
            }
            seeded.push((seed, std::mem::take(&mut candidate.reads)));
            admitted |= known.insert(target);
            false
        });
        if !admitted {
            break;
        }
    }
    // Only initialization updates used by a discrete seed belong here. Other
    // bindings keep their place in the ordinary initialization update pass.
    let mut needed = BTreeSet::new();
    let mut selected = Vec::new();
    for (seed, reads) in seeded.into_iter().rev() {
        if seed.source == InitialSeedSource::DiscreteEquation || needed.contains(&seed.target) {
            needed.extend(reads);
            selected.push(seed);
        }
    }
    selected.reverse();
    selected
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{BinaryOp, scalar_slot_p, scalar_slot_y};

    fn block(programs: Vec<Vec<LinearOp>>) -> ScalarProgramBlock {
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("initial_seed_rows_test.mo"),
            0,
            1,
        );
        let provenance = rumoca_core::ProvenanceSpan::new(span, "initial seed rows test").unwrap();
        ScalarProgramBlock::with_source_span(programs, provenance).unwrap()
    }

    fn copy_p(index: usize) -> Vec<LinearOp> {
        vec![
            LinearOp::LoadP { dst: 0, index },
            LinearOp::StoreOutput { src: 0 },
        ]
    }

    fn clock(index: u32) -> PeriodicClockId {
        serde_json::from_value(serde_json::json!(index)).unwrap()
    }

    fn run(index: usize, count: usize, role: SolveVariableStorageRole) -> SolveVariableStorageRun {
        SolveVariableStorageRun {
            base: scalar_slot_p(index),
            scalar_count: count,
            role,
            value_kind: crate::SolveVariableValueKind::Real,
        }
    }

    #[test]
    fn only_declared_parameters_constants_and_inputs_are_fixed_slots() {
        use SolveVariableStorageRole as Role;
        let runs = [
            run(0, 2, Role::Parameter),
            run(2, 1, Role::Constant),
            run(3, 1, Role::ExternalInput),
            run(4, 1, Role::DiscreteValue),
            run(5, 1, Role::DiscreteReal),
            SolveVariableStorageRun {
                base: scalar_slot_y(0),
                scalar_count: 1,
                role: Role::State,
                value_kind: crate::SolveVariableValueKind::Real,
            },
        ];
        // slot 6 would be a pre or memory slot: it belongs to no declared run
        assert_eq!(
            fixed_parameter_slots(&runs, [].iter()),
            BTreeSet::from([0, 1, 2, 3])
        );
    }

    #[test]
    fn a_parameter_the_initialization_system_solves_is_not_a_fixed_slot() {
        let runs = [run(0, 2, SolveVariableStorageRole::Parameter)];
        let solved = [scalar_slot_p(1), scalar_slot_y(0)];
        assert_eq!(
            fixed_parameter_slots(&runs, solved.iter()),
            BTreeSet::from([0])
        );
    }

    fn rows(seeded: &[InitialSeedRow]) -> Vec<usize> {
        seeded.iter().map(|seed| seed.row).collect()
    }

    fn discrete_seeds(
        rhs: &ScalarProgramBlock,
        targets: &[ScalarSlot],
        roles: &[DiscreteRowRole],
        owners: &[Option<PeriodicClockId>],
    ) -> Vec<InitialSeedRow> {
        order_initial_seeds(
            discrete_candidates(rhs, targets, roles, owners).collect(),
            &BTreeSet::from([0]),
            &[],
        )
    }

    #[test]
    fn a_row_reading_only_fixed_slots_is_seeded() {
        let rhs = block(vec![copy_p(0)]);
        let seeded = discrete_seeds(
            &rhs,
            &[scalar_slot_p(1)],
            &[DiscreteRowRole::Equation],
            &[None],
        );
        assert_eq!(
            seeded,
            vec![InitialSeedRow {
                source: InitialSeedSource::DiscreteEquation,
                row: 0,
                program: 0,
                output: 0,
                target: 1,
                pre_slot: None,
            }]
        );
    }

    #[test]
    fn discrete_seeds_wait_for_initialization_bindings_in_dependency_order() {
        use InitialSeedSource::{DiscreteEquation, InitializationUpdate};
        use SolveVariableStorageRole as Role;

        // p2 <- p1 <- p0, and then p4 <- p3 <- p2. Both blocks put the
        // consumer before its producer. p5 is independent; p6 reads a coordinate.
        let initialization =
            crate::InitializationSolveSystem::construct(crate::InitializationSystemInput {
                update_rhs: block(vec![
                    copy_p(1),
                    copy_p(0),
                    copy_p(0),
                    vec![
                        LinearOp::LoadY { dst: 0, index: 0 },
                        LinearOp::StoreOutput { src: 0 },
                    ],
                ]),
                update_targets: [2, 1, 5, 6].map(scalar_slot_p).to_vec(),
                ..Default::default()
            })
            .unwrap();
        let mut problem = SolveProblem {
            initialization,
            ..Default::default()
        };
        problem.solve_layout.variable_storage_runs = vec![
            run(0, 3, Role::Parameter),
            run(3, 2, Role::DiscreteValue),
            run(5, 2, Role::Parameter),
            run(7, 1, Role::DiscreteValue),
        ];
        problem.solve_layout.pre_param_bindings = [2, 4]
            .into_iter()
            .map(|index| PreParamBinding {
                dest_p_index: index + 6,
                source: PreParamSource::P { index },
                clock_schedule: None,
            })
            .collect();
        problem.discrete.rhs = block(vec![copy_p(3), copy_p(2), copy_p(6)]);
        problem.discrete.update_targets = [4, 3, 7].map(scalar_slot_p).to_vec();
        problem.discrete.row_roles = vec![DiscreteRowRole::Equation; 3];
        problem.discrete.clock_owners = vec![None; 3];

        let ordered: Vec<_> = problem
            .initial_seed_rows()
            .into_iter()
            .map(|seed| (seed.source, seed.row, seed.target, seed.pre_slot))
            .collect();
        assert_eq!(
            ordered,
            [
                (InitializationUpdate, 1, 1, None),
                (InitializationUpdate, 0, 2, None),
                (DiscreteEquation, 1, 3, None),
                (DiscreteEquation, 0, 4, Some(10)),
            ]
        );
    }

    #[test]
    fn a_chain_of_discrete_aliases_is_seeded_in_dependency_order() {
        // row 0: p[2] = p[1] + 1 reads row 1's target; row 1: p[1] = p[0]
        let rhs = block(vec![
            vec![
                LinearOp::LoadP { dst: 0, index: 1 },
                LinearOp::Const { dst: 1, value: 1.0 },
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Add,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ],
            copy_p(0),
        ]);
        let seeded = discrete_seeds(
            &rhs,
            &[scalar_slot_p(2), scalar_slot_p(1)],
            &[DiscreteRowRole::Equation, DiscreteRowRole::Equation],
            &[None, None],
        );
        assert_eq!(rows(&seeded), vec![1, 0]);
    }

    /// `p[2] = p[first] + p[first + 1]`, with both addends in one load.
    fn sum_of_adjacent(input: TensorInputKind, first: usize) -> Vec<LinearOp> {
        vec![
            LinearOp::TensorLoad {
                dst_start: 0,
                input,
                input_start: first,
                count: 2,
                seed_start: None,
                lanes: 1,
            },
            LinearOp::Binary {
                dst: 2,
                op: BinaryOp::Add,
                lhs: 0,
                rhs: 1,
            },
            LinearOp::StoreOutput { src: 2 },
        ]
    }

    #[test]
    fn a_row_loading_adjacent_parameters_at_once_is_seeded_after_both() {
        // row 0: p[2] = p[0] + p[1]; row 1: p[1] = p[0]. Slot 0 is fixed.
        let seeded = |sum| {
            let rhs = block(vec![sum, copy_p(0)]);
            let targets = [scalar_slot_p(2), scalar_slot_p(1)];
            rows(&discrete_seeds(
                &rhs,
                &targets,
                &[DiscreteRowRole::Equation; 2],
                &[None, None],
            ))
        };
        assert_eq!(seeded(sum_of_adjacent(TensorInputKind::P, 0)), vec![1, 0]);
        // Slot 4 is not fixed, and a coordinate is no parameter.
        assert_eq!(seeded(sum_of_adjacent(TensorInputKind::P, 3)), vec![1]);
        assert_eq!(seeded(sum_of_adjacent(TensorInputKind::Y, 0)), vec![1]);
    }

    #[test]
    fn rows_reading_a_coordinate_an_unseeded_slot_a_cycle_or_under_a_clock_stay_in_the_event_pass()
    {
        let rhs = block(vec![
            vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            copy_p(7),
            copy_p(4),
            copy_p(3),
            copy_p(0),
        ]);
        let seeded = discrete_seeds(
            &rhs,
            &[
                scalar_slot_p(1),
                scalar_slot_p(2),
                scalar_slot_p(3),
                scalar_slot_p(4),
                scalar_slot_p(5),
            ],
            &[DiscreteRowRole::Equation; 5],
            &[None, None, None, None, Some(clock(0))],
        );
        assert!(seeded.is_empty(), "{seeded:?}");
    }

    #[test]
    fn a_row_writing_a_coordinate_or_reading_its_own_target_is_not_seeded() {
        let rhs = block(vec![copy_p(0), copy_p(1)]);
        let seeded = discrete_seeds(
            &rhs,
            &[scalar_slot_y(0), scalar_slot_p(1)],
            &[DiscreteRowRole::Equation, DiscreteRowRole::Equation],
            &[None, None],
        );
        assert!(seeded.is_empty(), "{seeded:?}");
    }
}
