mod parameter_copies;

use crate::{
    ScalarSlot, SolveProblem, SolveVariableStorageRole as Role, SolveVariableStorageRun,
    SolveVariableValueKind as Kind, VarLayout,
};

#[test]
fn clock_guard_proof_distinguishes_identity_negation_and_constants() {
    use crate::{BinaryOp, LinearOp, UnaryOp};

    let guard = [
        LinearOp::LoadP { dst: 0, index: 2 },
        LinearOp::Unary {
            dst: 1,
            op: UnaryOp::Not,
            arg: 0,
        },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Or,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::Binary {
            dst: 3,
            op: BinaryOp::And,
            lhs: 0,
            rhs: 1,
        },
    ];
    for (output, table) in [[false, true], [true, false], [true, true], [false, false]]
        .into_iter()
        .enumerate()
    {
        assert_eq!(
            super::guard_truth_table(&guard, output as crate::Reg, Some(2)),
            Some(table)
        );
    }
    assert_eq!(super::guard_truth_table(&guard, 0, Some(1)), None);
    assert_eq!(super::guard_truth_table(&guard, 0, None), None);
}

fn input(base: usize, count: usize, kind: Kind) -> SolveVariableStorageRun {
    SolveVariableStorageRun {
        base: ScalarSlot::P {
            index: base,
            byte_offset: base.saturating_mul(8),
        },
        scalar_count: count,
        role: Role::ExternalInput,
        value_kind: kind,
    }
}

fn problem(capacity: usize, runs: Vec<SolveVariableStorageRun>) -> SolveProblem {
    let mut problem = SolveProblem {
        layout: VarLayout::from_parts(Default::default(), 0, capacity),
        ..Default::default()
    };
    problem.solve_layout.variable_storage_runs = runs;
    problem
}

#[test]
fn discrete_input_metadata_size_follows_declarations_not_cells() {
    let encoded = |count| {
        let problem = problem(count, vec![input(0, count, Kind::Integer)]);
        serde_json::to_vec(&super::discrete_inputs(&problem).unwrap())
            .unwrap()
            .len()
    };
    let small = encoded(6);
    let large = encoded(167_497);
    assert!(
        large <= small + 16,
        "one source declaration grew from {small} to {large} bytes"
    );
}

#[test]
fn discrete_input_runs_preserve_order_duplicates_and_selected_types() {
    let mut parameter = input(3, 2, Kind::Integer);
    parameter.role = Role::Parameter;
    let problem = problem(
        12,
        vec![
            input(6, 2, Kind::Boolean),
            input(0, 3, Kind::Real),
            parameter,
            input(10, 2, Kind::Enumeration),
            input(6, 1, Kind::Integer),
            input(0, 2, Kind::String),
        ],
    );
    let inputs = super::discrete_inputs(&problem).unwrap();
    let runs: Vec<_> = inputs
        .runs
        .iter()
        .map(|run| (run.p_base, run.count, run.seen_offset))
        .collect();
    assert_eq!(runs, [(6, 2, 0), (10, 2, 2), (6, 1, 4)]);
    assert_eq!(inputs.scalar_count, 5);
}

#[test]
fn discrete_input_runs_admit_empty_layout_and_zero_length_source_run() {
    let empty = super::discrete_inputs(&SolveProblem::default()).unwrap();
    assert!(empty.runs.is_empty());
    assert_eq!(empty.scalar_count, 0);
    let problem = problem(0, vec![input(0, 0, Kind::Integer)]);
    let zero = super::discrete_inputs(&problem).unwrap();
    assert_eq!(zero.runs.len(), 1);
    assert_eq!(zero.runs[0].count, 0);
    assert_eq!(zero.scalar_count, 0);
}

#[test]
fn discrete_input_runs_refuse_foreign_column_and_outside_capacity() {
    let mut foreign = input(0, 1, Kind::Integer);
    foreign.base = ScalarSlot::Y {
        index: 0,
        byte_offset: 0,
    };
    assert!(super::discrete_inputs(&problem(1, vec![foreign])).is_err());
    assert!(super::discrete_inputs(&problem(5, vec![input(4, 2, Kind::Boolean)])).is_err());
    let mut problem = problem(1, vec![input(0, 2, Kind::Integer)]);
    problem.solve_layout.compiled_parameter_len = 2;
    assert!(
        super::discrete_inputs(&problem).is_err(),
        "same frame owns capacity"
    );
}

#[test]
fn discrete_input_runs_refuse_parameter_and_seen_prefix_overflow() {
    let overflow = problem(usize::MAX, vec![input(usize::MAX, 1, Kind::Integer)]);
    assert_eq!(
        super::discrete_inputs(&overflow).unwrap_err(),
        "a discrete input parameter range overflowed"
    );
    let overflow = problem(
        usize::MAX,
        vec![
            input(0, usize::MAX, Kind::Integer),
            input(0, 1, Kind::Boolean),
        ],
    );
    assert_eq!(
        super::discrete_inputs(&overflow).unwrap_err(),
        "the discrete input history size overflowed"
    );
}

#[test]
fn discrete_input_selection_keeps_unselected_storage_unread() {
    let mut foreign = input(0, 1, Kind::Real);
    foreign.base = ScalarSlot::Y {
        index: 0,
        byte_offset: 0,
    };
    let excluded = super::discrete_inputs(&problem(0, vec![foreign])).unwrap();
    assert!(excluded.runs.is_empty());
    assert_eq!(excluded.scalar_count, 0);
}

#[test]
fn scalar_event_profile_serializes_only_the_current_input_run_contract() {
    let profile = super::validate(&crate::SolveModel::default()).unwrap();
    let json = serde_json::to_value(profile).unwrap();
    assert!(json.get("discrete_inputs").is_none());
    assert_eq!(json["discrete_input_runs"]["scalar_count"], 0);
    assert_eq!(json["discrete_input_runs"]["runs"], serde_json::json!([]));
}

#[test]
fn event_commit_snapshots_only_aliasing_parameter_history() {
    use crate::{PreParamBinding, PreParamSource};

    let mut model = crate::SolveModel::default();
    model.problem.layout = VarLayout::from_parts(Default::default(), 8, 8);
    model.problem.solve_layout.pre_param_bindings = vec![
        PreParamBinding {
            dest_p_index: 4,
            source: PreParamSource::P { index: 1 },
            clock_schedule: None,
        },
        PreParamBinding {
            dest_p_index: 5,
            source: PreParamSource::Y { index: 4 },
            clock_schedule: None,
        },
    ];
    assert!(!super::validate(&model).unwrap().pre_commit_needs_snapshot);

    model.problem.solve_layout.pre_param_bindings[1].source = PreParamSource::P { index: 4 };
    assert!(super::validate(&model).unwrap().pre_commit_needs_snapshot);
}

#[test]
fn the_component_replays_exactly_the_issued_clocked_guarded_order() {
    use crate::{
        ClockPartitionStep, DiscreteEventPreMode, DiscreteRowRole, GuardedAssignmentProgram,
        IntegratorHistoryEffect, LinearOp, PeriodicEventSchedule,
    };
    use rumoca_core::{SourceId, Span};

    let mut problem = SolveProblem::default();
    problem.clocks.periodic_event_schedules =
        vec![PeriodicEventSchedule::from_seconds(0.1, 0.0).unwrap()];
    let clock = problem.clocks.periodic_clock_id(0);
    let provenance = Span::from_offsets(SourceId::from_source_name("clocked-fixture.mo"), 0, 1)
        .require_provenance("guarded fixture")
        .unwrap();
    let guard = |destination, width, clocked: bool| {
        GuardedAssignmentProgram::checked(
            (0..width as crate::Reg)
                .flat_map(|register| {
                    [
                        LinearOp::LoadP {
                            dst: register,
                            index: 0,
                        },
                        LinearOp::StoreOutput { src: register },
                    ]
                })
                .collect(),
            provenance,
            [(crate::scalar_slot_p(destination), width)],
            DiscreteRowRole::Equation,
            DiscreteEventPreMode::FollowCurrent,
            false,
            IntegratorHistoryEffect::Preserve,
            clock.into_iter().filter(|_| clocked).collect(),
        )
        .unwrap()
    };
    let step = |program_index| ClockPartitionStep::GuardedAssignment { program_index };
    problem.discrete.guarded_assignments =
        vec![guard(2, 3, true), guard(5, 1, false), guard(6, 2, true)];

    // Rank order, not program order; each step commits its own output range.
    problem.discrete.clock_partition_order = vec![
        step(2),
        ClockPartitionStep::Intermediate { row: 0 },
        step(0),
    ];
    let ordered = super::clock_partition::ordered_guarded_programs(&problem).unwrap();
    let ordered: Vec<_> = ordered
        .iter()
        .map(|step| (step.program, step.begin, step.end))
        .collect();
    assert_eq!(ordered, [(2, 4, 6), (0, 0, 3)]);

    // Each refusal by its own reason, so one cannot stand in for another.
    let exactly = "the clock partition order must name exactly the clocked guarded assignments";
    let only_guarded = "the C profile orders a clock partition only through guarded assignments";
    let rows = ClockPartitionStep::ScalarRows {
        start_row: 0,
        count: 1,
    };
    let update = ClockPartitionStep::StructuredUpdate { update_index: 0 };
    let transaction = ClockPartitionStep::EventTransaction { program_index: 0 };
    for (refused, reason) in [
        (
            vec![step(2), step(0), step(2)],
            "a clock partition step repeats a guarded assignment",
        ),
        (vec![step(2)], exactly),
        (vec![step(2), step(0), step(1)], exactly),
        (
            vec![step(2), step(0), step(3)],
            "a clock partition step names a guarded assignment outside the plan",
        ),
        (vec![step(2), step(0), rows], only_guarded),
        (vec![step(2), update, step(0)], only_guarded),
        (vec![transaction, step(2), step(0)], only_guarded),
    ] {
        problem.discrete.clock_partition_order = refused;
        let found = super::clock_partition::ordered_guarded_programs(&problem).map(|_| ());
        assert_eq!(found, Err(reason));
    }

    // The component seeds and restores overridden relation memories around the
    // ordered steps, so a clocked owner may not write one.
    problem.discrete.clock_partition_order = vec![step(2), step(0)];
    problem.events.root_relation_memory_targets = vec![Some(crate::scalar_slot_p(3))];
    assert_eq!(
        super::clock_partition::ordered_guarded_programs(&problem).map(|_| ()),
        Err("a clocked guarded assignment writes a root relation memory")
    );
    problem.events.root_relation_memory_targets = vec![Some(crate::scalar_slot_p(5))];
    assert!(super::clock_partition::ordered_guarded_programs(&problem).is_ok());
}

#[test]
fn guarded_commit_runs_merge_consecutive_slots_within_one_clock_run() {
    use super::{GuardedCommitRun, Slot, guarded_commit_runs};

    let slot = |column, index| Slot { column, index };
    // p[10..=12] under clock run 0, then p[13] starts clock run 1, then a
    // y slot and a gap in p.
    let targets = [
        slot("p", 10),
        slot("p", 11),
        slot("p", 12),
        slot("p", 13),
        slot("y", 14),
        slot("y", 15),
        slot("p", 20),
    ];
    let clock_runs = [(0, vec![0]), (3, vec![1])];
    let run = |clock_run, staged, column, index, count| GuardedCommitRun {
        clock_run,
        staged,
        column,
        index,
        count,
    };
    assert_eq!(
        guarded_commit_runs(&targets, &clock_runs),
        vec![
            run(0, 0, "p", 10, 3),
            run(1, 3, "p", 13, 1),
            run(1, 4, "y", 14, 2),
            run(1, 6, "p", 20, 1),
        ]
    );
    assert!(guarded_commit_runs(&[], &[]).is_empty());
}
