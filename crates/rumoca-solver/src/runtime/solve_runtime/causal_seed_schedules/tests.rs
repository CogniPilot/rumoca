use super::*;
use solve::{BinaryOp as B, LinearOp as L};

/// Two states, then y2 = 2*y1 + p0, y3 = y0 + y2. With only state 0
/// active, program 1 reads program 0's skipped (zero-tangent) target.
fn prunable_executor() -> CausalSeedSchedules {
    let first = vec![
        L::LoadY { dst: 0, index: 1 },
        L::Const { dst: 1, value: 2.0 },
        L::Binary {
            dst: 2,
            op: B::Mul,
            lhs: 0,
            rhs: 1,
        },
        L::LoadP { dst: 3, index: 0 },
        L::Binary {
            dst: 4,
            op: B::Add,
            lhs: 2,
            rhs: 3,
        },
        L::StoreOutput { src: 4 },
    ];
    let second = vec![
        L::LoadY { dst: 0, index: 0 },
        L::LoadY { dst: 1, index: 2 },
        L::Binary {
            dst: 2,
            op: B::Add,
            lhs: 0,
            rhs: 1,
        },
        L::StoreOutput { src: 2 },
    ];
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("pruned_seed.mo"),
        1,
        2,
    );
    let primal = solve::ScalarProgramBlock::with_output_indices(
        vec![first, second],
        vec![span; 2],
        vec![0, 1],
    )
    .unwrap();
    let tangent = solve_eval::ad::lower_scalar_program_block_full_jvp(&primal, 4).unwrap();
    let leaves = [
        solve::LeafDependencies::Bounded(solve::IndexIntervals::of([1])),
        solve::LeafDependencies::Bounded(solve::IndexIntervals::of([0, 1])),
    ];
    let cones = StateCones::from_leaves(2, &[vec![Some(&leaves[0])], vec![Some(&leaves[1])]]);
    let schedule = SeedSchedule::prepare(tangent, vec![vec![2], vec![3]], cones, None).unwrap();
    let mut schedules = CausalSeedSchedules {
        state_count: 2,
        ..Default::default()
    };
    schedules
        .schedules
        .insert(Default::default(), Rc::new(schedule));
    schedules
}

#[test]
fn pruned_sweep_matches_full_sweep_with_a_skipped_dependency_and_parameter_seed() {
    let executor = prunable_executor();
    let id = solve::RefreshSequenceId::default();
    let schedule = &executor.schedules[&id];
    let lin = AlgebraicLinearization {
        t: 0.0,
        params: &[3.0],
        settle: AlgebraicSettle {
            tol: 1e-10,
            max_iters: 4,
        },
    };
    let y = [5.0, 7.0, 17.0, 22.0];
    for (sx, sy, sp) in [
        (1.0, 0.0, 0.0),
        (-2.0, 0.0, 0.0),
        (0.0, 1.0, 0.0),
        (1.0, 0.0, 2.0),
    ] {
        let mut pruned = [sx, sy, 0.0, 0.0, sp];
        let mut full = pruned;
        schedule
            .apply(
                lin,
                &y,
                &mut full,
                RowEvalContext::default(),
                &mut Vec::new(),
            )
            .unwrap();
        executor
            .apply_stages(
                &[(false, id)],
                lin,
                &y,
                &mut pruned,
                RowEvalContext::default(),
            )
            .unwrap();
        assert_eq!(pruned.map(f64::to_bits), full.map(f64::to_bits));
        assert_eq!(pruned, [sx, sy, 2.0 * sy + sp, sx + 2.0 * sy + sp, sp]);
        if sy == 0.0 && sp == 0.0 {
            assert_eq!(&*executor.selected.borrow(), &[1], "program 0 was skipped");
        }
    }
}

fn executor(fail_second: bool) -> CausalSeedSchedules {
    let first = vec![
        L::LoadY { dst: 0, index: 0 },
        L::LoadP { dst: 1, index: 0 },
        L::LoadTime { dst: 2 },
        L::Binary {
            dst: 3,
            op: B::Add,
            lhs: 1,
            rhs: 2,
        },
        L::Binary {
            dst: 4,
            op: B::Mul,
            lhs: 0,
            rhs: 3,
        },
        L::StoreOutput { src: 4 },
    ];
    let second = if fail_second {
        vec![
            L::LoadY { dst: 0, index: 1 },
            L::Const { dst: 1, value: 0.0 },
            L::Const { dst: 2, value: 1.0 },
            L::TableLookup {
                clock: None,
                quantity: rumoca_core::table_runtime::TableQuantity::Value,
                dst: 3,
                table_id: 1,
                column: 2,
                input: 0,
            },
            L::StoreOutput { src: 3 },
        ]
    } else {
        vec![
            L::LoadY { dst: 0, index: 1 },
            L::LoadY { dst: 1, index: 0 },
            L::Binary {
                dst: 2,
                op: B::Add,
                lhs: 0,
                rhs: 1,
            },
            L::StoreOutput { src: 2 },
        ]
    };
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("causal_seed.mo"),
        1,
        2,
    );
    let primal = solve::ScalarProgramBlock::with_output_indices(
        vec![first, second],
        vec![span; 2],
        vec![0, 1],
    )
    .unwrap();
    let tangent = solve_eval::ad::lower_scalar_program_block_full_jvp(&primal, 3).unwrap();
    let schedule = SeedSchedule::prepare(tangent, vec![vec![1], vec![2]], None, None).unwrap();
    let mut schedules = CausalSeedSchedules::default();
    schedules
        .schedules
        .insert(Default::default(), Rc::new(schedule));
    schedules
}

#[test]
fn seed_construction_preserves_scalar_and_range_output_commits() {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("seed_stores.mo"),
        1,
        2,
    );
    let backend: Rc<dyn SolveExecutionBackend> = Rc::new(test_kernels::ReferenceBackend);
    for stores in [
        vec![L::StoreOutput { src: 0 }, L::StoreOutput { src: 1 }],
        vec![L::StoreOutputRange {
            start: 0,
            count: 2,
            stride: 1,
        }],
    ] {
        let mut first = vec![L::LoadY { dst: 0, index: 0 }, L::LoadP { dst: 1, index: 0 }];
        first.extend(stores);
        let second = vec![L::LoadY { dst: 0, index: 2 }, L::StoreOutput { src: 0 }];
        let primal = solve::ScalarProgramBlock::with_output_indices(
            vec![first, second],
            vec![span; 2],
            vec![0, 1, 2],
        )
        .unwrap();
        let directional = solve_eval::ad::lower_scalar_program_block_full_jvp(&primal, 4).unwrap();
        for backend in [None, Some(&backend)] {
            let schedule = SeedSchedule::prepare(
                directional.clone(),
                vec![vec![2, 1], vec![3]],
                None,
                backend,
            )
            .unwrap();
            let mut seed = [2.0, 99.0, 88.0, 77.0, -0.0];
            schedule
                .apply(
                    AlgebraicLinearization {
                        t: 0.0,
                        params: &[3.0],
                        settle: AlgebraicSettle {
                            tol: 1e-10,
                            max_iters: 4,
                        },
                    },
                    &[5.0, 3.0, 5.0, 5.0],
                    &mut seed,
                    RowEvalContext::default(),
                    &mut Vec::new(),
                )
                .unwrap();
            assert_eq!(
                seed.map(f64::to_bits),
                [2.0, -0.0, 2.0, 2.0, -0.0].map(f64::to_bits)
            );
        }
    }
}

fn execute(
    executor: &CausalSeedSchedules,
    y: &[f64],
    p: &[f64],
    time: f64,
    seed: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    executor.apply_selected(
        &[(false, Default::default())],
        AlgebraicLinearization {
            t: time,
            params: p,
            settle: AlgebraicSettle {
                tol: 1e-10,
                max_iters: 4,
            },
        },
        y,
        seed,
        RowEvalContext::default(),
    )
}

#[test]
fn full_parameter_seed_and_prior_segment_commit_remain_live_on_every_call() {
    let executor = executor(false);
    for (x, p, time, sx, sp) in [
        (2.0, 3.0, 0.0, 1.0, 0.0),
        (2.0, 3.0, 0.0, -2.0, 1.0),
        (4.0, 5.0, 0.5, 2.0, -1.0),
    ] {
        let mut seed = [sx, 99.0, 88.0, sp];
        let y = [x, (p + time) * x, (p + time + 1.0) * x];
        execute(&executor, &y, &[p], time, &mut seed).unwrap();
        let first = (p + time) * sx + x * sp;
        assert_eq!(seed, [sx, first, first + sx, sp]);
    }
}

#[test]
fn a_later_segment_failure_restores_every_incoming_seed_bit() {
    let executor = executor(true);
    let mut seed: [f64; 4] = [1.0, 99.0, 88.0, -0.0];
    let before = seed.map(f64::to_bits);
    let mut unprotected = seed;
    let lin = AlgebraicLinearization {
        t: 0.0,
        params: &[3.0],
        settle: AlgebraicSettle {
            tol: 1e-10,
            max_iters: 4,
        },
    };
    assert!(
        executor
            .apply_stages(
                &[(false, Default::default())],
                lin,
                &[2.0, 6.0, 8.0],
                &mut unprotected,
                RowEvalContext::default()
            )
            .is_err()
    );
    assert_eq!(
        unprotected[1], 3.0,
        "the first segment committed before the table fault"
    );
    assert_eq!(unprotected[2], 88.0);
    assert!(execute(&executor, &[2.0, 6.0, 8.0], &[3.0], 0.0, &mut seed).is_err());
    assert_eq!(seed.map(f64::to_bits), before);
}

#[test]
fn an_uncertified_plan_declines_without_touching_seed_storage() {
    let executor = executor(false);
    let mut seed: [f64; 4] = [-0.0, 99.0, 88.0, -0.0];
    let before = seed.map(f64::to_bits);
    let lin = AlgebraicLinearization {
        t: 0.0,
        params: &[3.0],
        settle: AlgebraicSettle {
            tol: 1e-10,
            max_iters: 4,
        },
    };
    assert!(
        !executor
            .apply(
                &solve::RefreshPlan::default(),
                lin,
                &[2.0, 6.0, 8.0],
                &mut seed,
                RowEvalContext::default()
            )
            .unwrap()
    );
    assert_eq!(seed.map(f64::to_bits), before);
}

#[test]
fn mixed_projection_failure_restores_the_entire_incoming_seed() {
    let mut schedules = executor(false);
    schedules.mixed_steps = vec![
        mixed::Step::Assignment(Default::default()),
        mixed::Step::Projection {
            block_index: 0,
            plan: Default::default(),
        },
    ]
    .into();
    let original = [2.0, 9.0, 8.0, 3.0];
    let mut seed = original;
    let result = schedules.apply_mixed(
        AlgebraicLinearization {
            t: 0.0,
            params: &[3.0],
            settle: AlgebraicSettle {
                tol: 1e-10,
                max_iters: 4,
            },
        },
        &[2.0, 6.0, 8.0],
        &mut seed,
        RowEvalContext::default(),
        |_, _, seed| {
            seed[2] = 42.0;
            Err(RuntimeSolveError::solve_ir("directed projection refusal"))
        },
    );
    assert!(result.is_err());
    assert_eq!(seed, original);
}

#[test]
fn missing_mixed_assignment_declines_before_any_projection_or_seed_mutation() {
    let mut schedules = executor(false);
    schedules.mixed_steps = vec![
        mixed::Step::Projection {
            block_index: 0,
            plan: Default::default(),
        },
        mixed::Step::Assignment(Default::default()),
    ]
    .into();
    schedules.schedules.clear();
    let original = [1.0, 2.0, 3.0, 4.0];
    let mut seed = original;
    let accepted = schedules
        .apply_mixed(
            AlgebraicLinearization {
                t: 0.0,
                params: &[3.0],
                settle: AlgebraicSettle {
                    tol: 1e-10,
                    max_iters: 4,
                },
            },
            &[2.0, 6.0, 8.0],
            &mut seed,
            RowEvalContext::default(),
            |_, _, _| panic!("unprepared sweep executed a projection"),
        )
        .unwrap();
    assert!(!accepted);
    assert_eq!(seed, original);
}
