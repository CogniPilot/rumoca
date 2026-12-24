use super::*;
use crate::BinaryOp;

/// Six derivative rows, the first static and the rest dynamic; each reads its
/// own state and one other value (a constant, a parameter, states and time).
fn trial_refresh() -> (ComputeBlock, ContinuousRefreshOwners) {
    let values = [
        LinearOp::Const { dst: 1, value: 2.0 },
        LinearOp::LoadP { dst: 1, index: 3 },
        LinearOp::LoadY { dst: 1, index: 2 },
        LinearOp::LoadTime { dst: 1 },
        LinearOp::LoadY { dst: 1, index: 4 },
        LinearOp::LoadY { dst: 1, index: 0 },
    ];
    let programs: Vec<_> = values
        .into_iter()
        .enumerate()
        .map(|(i, value)| {
            vec![
                LinearOp::LoadY {
                    dst: 0,
                    index: i + 1,
                },
                value,
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Sub,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ]
        })
        .collect();
    let rows = programs
        .iter()
        .enumerate()
        .map(|(i, ops)| {
            let target = i + 1;
            AlgebraicRefreshRow::checked(AlgebraicRefreshRowDraft {
                owner_id: RefreshRowOwnerId::checked(i).unwrap(),
                source: RefreshScalarProgramSource::checked(0, i).unwrap(),
                equation_index: i,
                output_offset: 0,
                target_index: target,
                assignment_target: Some(target),
                assignment_shape: canonical_assignment_shape_for_output(ops, 0, target),
                direct_assignment_certified: true,
                exact_assignment_certified: true,
            })
            .unwrap()
        })
        .collect::<Vec<_>>();
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("trial_refresh.mo"),
        0,
        1,
    );
    let source = ComputeBlock::from_scalar_program_block(
        ScalarProgramBlock::with_source_span(
            programs,
            rumoca_core::ProvenanceSpan::new(span, "trial refresh").unwrap(),
        )
        .unwrap(),
    );
    let derivative = RefreshPlan {
        static_causal_seed_rows: selection(rows.len(), [0]),
        dynamic_causal_seed_rows: selection(rows.len(), 1..rows.len()),
        causal_seed_rows: selection(rows.len(), 0..rows.len()),
        causal_solution_certified: true,
        rows,
        ..RefreshPlan::default()
    };
    let owners = ContinuousRefreshOwners::checked_for_source(
        &source,
        RefreshPlan::default(),
        derivative,
        RefreshPlan::default(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        Vec::new(),
    )
    .unwrap();
    (source, owners)
}

#[test]
fn trial_remainder_skips_held_reads_but_keeps_time_and_state_dependencies() {
    let (source, mut owners) = trial_refresh();
    let remainder = owners.derivative_trial_remainder().unwrap();
    let targets = remainder
        .program_ids()
        .iter()
        .flat_map(|id| {
            owners
                .exact_assignment_program(*id)
                .unwrap()
                .target_indices()
                .iter()
                .copied()
        })
        .collect::<Vec<_>>();
    assert_eq!(targets, [4, 5, 6]);
    owners.validate_against(&source).unwrap();

    // A wire rebuild reissues the schedule from the original source.
    let bytes = serde_json::to_vec(&owners).unwrap();
    let mut replay: ContinuousRefreshOwners = serde_json::from_slice(&bytes).unwrap();
    assert!(replay.derivative_trial_remainder().is_none());
    replay.rebuild_exact_assignment_programs(&source).unwrap();
    assert_eq!(
        replay.derivative_trial_remainder().unwrap().program_ids(),
        remainder.program_ids()
    );

    owners
        .exact_assignment_schedules
        .last_mut()
        .unwrap()
        .program_ids = Box::default();
    assert!(owners.validate_against(&source).is_err());
}
