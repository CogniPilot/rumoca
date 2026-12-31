use super::*;
use rumoca_ir_solve::BinaryOp;

#[test]
fn bound_directional_entry_retains_its_exact_source_and_local_output_tuple() {
    let source = aggregate_and_table();
    let compiled = compile_jacobian_scalar_program_block(&source).unwrap();
    assert!(compiled.bind_program(&aggregate_and_table(), 0).is_err());
    assert!(compiled.bind_program(&source, 2).is_err());
    let entry = compiled.bind_program(&source.clone(), 0).unwrap();
    drop(compiled);
    let mut output = [0.0; 2];
    entry
        .call(
            rumoca_eval_solve::JacobianEvalInputs {
                y: &[3.0],
                p: &[2.0],
                t: 0.5,
                seed: &[4.0, -2.0],
            },
            &[],
            &mut output,
        )
        .unwrap();
    assert_eq!(output, [14.0, -1.0]);
}

#[test]
fn grouped_native_jvp_returns_all_outputs_in_one_invocation() {
    let compiled = compile_jacobian_scalar_program_block(&aggregate_and_table()).unwrap();
    let mut out = vec![99.0; 12];
    for (i, (y, p, t, seed, expected)) in [
        (3.0, 2.0, 0.5, [4.0, -2.0], [14.0, -1.0]),
        (-1.0, 8.0, 2.0, [2.0, 3.0], [6.0, 6.0]),
    ]
    .into_iter()
    .enumerate()
    {
        compiled
            .call_program_outputs(
                0,
                rumoca_eval_solve::JacobianEvalInputs {
                    y: &[y],
                    p: &[p],
                    t,
                    seed: &seed,
                },
                &[],
                &mut out,
            )
            .unwrap();
        assert_eq!(out, expected);
        assert_eq!(compiled.jit.program_call_count(), i + 1);
    }
}

#[test]
fn grouped_native_jvp_checks_extents_and_external_tables() {
    let compiled = compile_jacobian_scalar_program_block(&aggregate_and_table()).unwrap();
    let mut out = vec![9.0, 8.0];
    let inputs = rumoca_eval_solve::JacobianEvalInputs {
        y: &[3.0],
        p: &[2.0],
        t: 0.5,
        seed: &[4.0, -2.0],
    };
    assert!(
        compiled
            .call_program_outputs(2, inputs, &[], &mut out)
            .is_err()
    );
    for invalid in [
        rumoca_eval_solve::JacobianEvalInputs { y: &[], ..inputs },
        rumoca_eval_solve::JacobianEvalInputs { p: &[], ..inputs },
        rumoca_eval_solve::JacobianEvalInputs {
            seed: &[4.0],
            ..inputs
        },
    ] {
        assert!(
            compiled
                .call_program_outputs(0, invalid, &[], &mut out)
                .is_err()
        );
    }
    assert_eq!(compiled.jit.program_call_count(), 0);
    assert!(
        compiled
            .call_program_outputs(1, inputs, &[], &mut out)
            .is_err()
    );
    assert_eq!(out, [9.0, 8.0]);
    let tables = [ExternalTableData {
        id: 42,
        data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    compiled
        .call_program_outputs(1, inputs, &tables, &mut out)
        .unwrap();
    assert_eq!(out, [12.0]);
}

fn aggregate_and_table() -> ScalarProgramBlock {
    ScalarProgramBlock::with_output_indices(
        vec![
            vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::LoadSeed { dst: 1, index: 0 },
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Mul,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::LoadP { dst: 3, index: 0 },
                LinearOp::LoadTime { dst: 4 },
                LinearOp::LoadSeed { dst: 5, index: 1 },
                LinearOp::Binary {
                    dst: 6,
                    op: BinaryOp::Add,
                    lhs: 2,
                    rhs: 3,
                },
                LinearOp::Binary {
                    dst: 7,
                    op: BinaryOp::Mul,
                    lhs: 4,
                    rhs: 5,
                },
                LinearOp::StoreOutputRange {
                    start: 6,
                    count: 2,
                    stride: 1,
                },
            ],
            vec![
                LinearOp::Const {
                    dst: 0,
                    value: 42.0,
                },
                LinearOp::Const { dst: 1, value: 1.0 },
                LinearOp::Const { dst: 2, value: 1.0 },
                LinearOp::TableLookup {
                    clock: None,
                    quantity: rumoca_core::table_runtime::TableQuantity::Value,
                    dst: 3,
                    table_id: 0,
                    column: 1,
                    input: 2,
                },
                LinearOp::StoreOutput { src: 3 },
            ],
        ],
        vec![fixture_span(); 2],
        vec![7, 3, 11],
    )
    .unwrap()
}

#[test]
fn selected_native_jvp_preserves_aggregate_coordinates_and_skips_other_programs() {
    let compiled = compile_jacobian_scalar_program_block(&aggregate_and_table()).unwrap();
    for (y, p, time, seed, expected) in [
        (3.0, 2.0, 0.5, [4.0, -2.0], [14.0, -1.0]),
        (-1.0, 8.0, 2.0, [2.0, 3.0], [6.0, 6.0]),
    ] {
        for (offset, value) in expected.into_iter().enumerate() {
            assert_eq!(
                compiled
                    .call_program_output((0, offset), &[y], &[p], time, &seed, &[])
                    .unwrap(),
                value,
            );
        }
        let mut all = [-1.0; 12];
        assert!(
            compiled.call(&[y], &[p], time, &seed, &mut all).is_err(),
            "the unrelated table program must fail without its external table"
        );
    }
}

#[test]
fn selected_native_jvp_preserves_external_tables_and_sparse_full_output_placement() {
    let compiled = compile_jacobian_scalar_program_block(&aggregate_and_table()).unwrap();
    let tables = [ExternalTableData {
        id: 42,
        data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    assert!(
        compiled
            .call_program_output((1, 0), &[3.0], &[2.0], 0.5, &[4.0, -2.0], &[])
            .is_err()
    );
    assert_eq!(
        compiled
            .call_program_output((1, 0), &[3.0], &[2.0], 0.5, &[4.0, -2.0], &tables)
            .unwrap(),
        12.0
    );
    let mut all = [-99.0; 12];
    compiled
        .call_with_external_tables(&[3.0], &[2.0], 0.5, &[4.0, -2.0], &tables, &mut all)
        .unwrap();
    let mut expected = [-99.0; 12];
    expected[7] = 14.0;
    expected[3] = -1.0;
    expected[11] = 12.0;
    assert_eq!(all, expected);
}

#[test]
fn selected_native_jvp_checks_coordinates_and_input_extents_before_execution() {
    let compiled = compile_jacobian_scalar_program_block(&aggregate_and_table()).unwrap();
    for coordinate in [(2, 0), (0, 2), (usize::MAX, 0), (0, usize::MAX)] {
        assert!(
            compiled
                .call_program_output(coordinate, &[3.0], &[2.0], 0.5, &[4.0, -2.0], &[])
                .is_err()
        );
    }
    assert!(
        compiled
            .call_program_output((0, 0), &[], &[2.0], 0.5, &[4.0, -2.0], &[])
            .is_err()
    );
    assert!(
        compiled
            .call_program_output((0, 0), &[3.0], &[], 0.5, &[4.0, -2.0], &[])
            .is_err()
    );
    assert!(
        compiled
            .call_program_output((0, 0), &[3.0], &[2.0], 0.5, &[4.0], &[])
            .is_err()
    );
}

#[test]
fn native_jvp_outputs_at_coordinates_match_one_call_each_and_prevalidate() {
    let compiled = compile_jacobian_scalar_program_block(&aggregate_and_table()).unwrap();
    let tables = [ExternalTableData {
        id: 42,
        data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    let (y, p, t, seed) = ([3.0], [2.0], 0.5, [4.0, -2.0]);
    let inputs = rumoca_eval_solve::JacobianEvalInputs {
        y: &y,
        p: &p,
        t,
        seed: &seed,
    };
    let coordinates = [(1, 0), (0, 1), (0, 0), (0, 1)];
    let mut out = [0.0; 4];
    compiled
        .call_program_outputs_at(&coordinates, inputs, &tables, &mut out)
        .unwrap();
    for (&coordinate, &value) in coordinates.iter().zip(&out) {
        let single = compiled
            .call_program_output(coordinate, &y, &p, t, &seed, &tables)
            .unwrap();
        assert_eq!(value.to_bits(), single.to_bits());
    }
    let mut untouched = [7.0; 2];
    for coordinates in [[(0, 0), (2, 0)], [(0, 0), (0, 2)]] {
        assert!(
            compiled
                .call_program_outputs_at(&coordinates, inputs, &tables, &mut untouched)
                .is_err()
        );
    }
    assert!(
        compiled
            .call_program_outputs_at(&[(0, 0); 3], inputs, &tables, &mut untouched)
            .is_err(),
        "the output slice must hold one value per coordinate"
    );
    assert_eq!(untouched, [7.0; 2]);
}

#[test]
fn failed_selected_jvp_keeps_the_transaction_private_and_allows_a_new_seed() {
    let compiled = compile_jacobian_scalar_program_block(&aggregate_and_table()).unwrap();
    let inputs = rumoca_eval_solve::JacobianEvalInputs {
        y: &[3.0],
        p: &[2.0],
        t: 0.5,
        seed: &[4.0, -2.0],
    };
    let mut out = [17.0, 11.0];
    assert!(
        compiled
            .call_program_outputs_at(&[(0, 0), (1, 0)], inputs, &[], &mut out)
            .is_err()
    );
    assert_eq!(compiled.jit.program_call_count(), 2);
    assert_eq!(out, [17.0, 11.0]);

    let inputs = rumoca_eval_solve::JacobianEvalInputs {
        seed: &[2.0, 3.0],
        ..inputs
    };
    compiled
        .call_program_outputs_at(&[(0, 0)], inputs, &[], &mut out)
        .unwrap();
    assert_eq!(out, [8.0, 11.0]);
    assert_eq!(compiled.jit.program_call_count(), 3);
}

/// `2 seed[0]`, then `y[0] seed[1]`, then a lookup in table 0.
fn committed_chain() -> ScalarProgramBlock {
    ScalarProgramBlock::with_output_indices(
        vec![
            vec![
                LinearOp::Const { dst: 0, value: 2.0 },
                LinearOp::LoadSeed { dst: 1, index: 0 },
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Mul,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ],
            vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::LoadSeed { dst: 1, index: 1 },
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Mul,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ],
            vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::Const { dst: 1, value: 1.0 },
                LinearOp::TableLookup {
                    clock: None,
                    quantity: rumoca_core::table_runtime::TableQuantity::Value,
                    dst: 2,
                    table_id: 0,
                    column: 1,
                    input: 0,
                },
                LinearOp::StoreOutput { src: 2 },
            ],
        ],
        vec![fixture_span(); 3],
        vec![0, 1, 2],
    )
    .unwrap()
}

/// Commit each program's single output into seed slot `program + 1`.
fn commit_next(program: usize, outputs: &[f64], seed: &mut [f64]) -> Result<(), CompileError> {
    seed[program + 1] = outputs[0];
    Ok(())
}

#[test]
fn selected_programs_commit_only_the_listed_subset_in_list_order() {
    let compiled = compile_jacobian_scalar_program_block(&committed_chain()).unwrap();
    let mut seed = [0.5, 7.0, 11.0, 13.0];
    let mut committed = Vec::new();
    let calls = compiled.jit.program_call_count();
    compiled
        .call_selected_programs_committing(
            &[1, 0, 1],
            (&[3.0], &[0.0], 0.0),
            &mut seed,
            &[],
            &mut |program, outputs, seed| {
                committed.push((program, outputs[0]));
                commit_next(program, outputs, seed)
            },
        )
        .unwrap();
    assert_eq!(committed, [(1, 21.0), (0, 1.0), (1, 3.0)]);
    assert_eq!(seed, [0.5, 1.0, 3.0, 13.0]);
    assert_eq!(compiled.jit.program_call_count(), calls + 3);
    // Program 2 needs an absent external table: executing it would fail.
}

#[test]
fn selected_programs_reject_all_invalid_indices_before_any_execution() {
    let compiled = compile_jacobian_scalar_program_block(&committed_chain()).unwrap();
    let calls = compiled.jit.program_call_count();
    for invalid in [3, usize::MAX] {
        let mut seed = [0.5, 7.0, 11.0, 13.0];
        let before = seed.map(f64::to_bits);
        let mut committed = 0;
        let error = compiled
            .call_selected_programs_committing(
                &[0, invalid],
                (&[3.0], &[0.0], 0.0),
                &mut seed,
                &[],
                &mut |program, outputs, seed| {
                    committed += 1;
                    commit_next(program, outputs, seed)
                },
            )
            .unwrap_err();
        assert!(error.to_string().contains("outside compiled rows"));
        assert_eq!(seed.map(f64::to_bits), before);
        assert_eq!(committed, 0);
        assert_eq!(compiled.jit.program_call_count(), calls);
    }
}

#[test]
fn committed_programs_read_earlier_commits_like_one_program_at_a_time() {
    let compiled = compile_jacobian_scalar_program_block(&committed_chain()).unwrap();
    let (y, p) = ([3.0], [0.0]);
    let mut committed = [0.5, 0.0, 0.0, 0.0];
    compiled
        .call_selected_programs_committing(
            &[0, 1],
            (&y, &p, 0.0),
            &mut committed,
            &[],
            &mut commit_next,
        )
        .unwrap();
    let mut stepwise = [0.5, 0.0, 0.0, 0.0];
    let mut out = Vec::new();
    for program in 0..2 {
        let inputs = rumoca_eval_solve::JacobianEvalInputs {
            y: &y,
            p: &p,
            t: 0.0,
            seed: &stepwise,
        };
        compiled
            .call_program_outputs(program, inputs, &[], &mut out)
            .unwrap();
        commit_next(program, &out, &mut stepwise).unwrap();
    }
    assert_eq!(committed.map(f64::to_bits), stepwise.map(f64::to_bits));
    assert_eq!(committed, [0.5, 1.0, 3.0, 0.0]);
}

#[test]
fn a_failing_program_commits_nothing_and_keeps_earlier_commits() {
    let compiled = compile_jacobian_scalar_program_block(&committed_chain()).unwrap();
    let (y, p) = ([3.0], [0.0]);
    let mut seed = [0.5, 0.0, 0.0, -5.0];
    let error = compiled
        .call_selected_programs_committing(
            &[0, 1, 2],
            (&y, &p, 0.0),
            &mut seed,
            &[],
            &mut commit_next,
        )
        .unwrap_err();
    assert_eq!(seed, [0.5, 1.0, 3.0, -5.0]);
    let mut out = Vec::new();
    let inputs = rumoca_eval_solve::JacobianEvalInputs {
        y: &y,
        p: &p,
        t: 0.0,
        seed: &seed,
    };
    let alone = compiled
        .call_program_outputs(2, inputs, &[], &mut out)
        .unwrap_err();
    assert_eq!(error.to_string(), alone.to_string());
}

#[test]
fn a_failing_commit_stops_before_the_next_program() {
    let compiled = compile_jacobian_scalar_program_block(&committed_chain()).unwrap();
    let mut seed = [0.5, 0.0, 0.0, 0.0];
    let calls = compiled.jit.program_call_count();
    let error = compiled
        .call_selected_programs_committing(
            &[0, 1, 2],
            (&[3.0], &[0.0], 0.0),
            &mut seed,
            &[],
            &mut |program, _, _| {
                if program == 0 {
                    Err(CompileError::Input("refused commit".to_string()))
                } else {
                    Ok(())
                }
            },
        )
        .unwrap_err();
    assert!(error.to_string().contains("refused commit"));
    assert_eq!(seed, [0.5, 0.0, 0.0, 0.0]);
    assert_eq!(compiled.jit.program_call_count(), calls + 1);
}

#[test]
fn committed_programs_check_extents_before_any_program_runs() {
    let compiled = compile_jacobian_scalar_program_block(&committed_chain()).unwrap();
    let calls = compiled.jit.program_call_count();
    let mut committed = 0;
    let mut count = |_: usize, _: &[f64], _: &mut [f64]| -> Result<(), CompileError> {
        committed += 1;
        Ok(())
    };
    let mut short_seed = [0.5];
    assert!(
        compiled
            .call_selected_programs_committing(
                &[0, 1],
                (&[3.0], &[0.0], 0.0),
                &mut short_seed,
                &[],
                &mut count
            )
            .is_err()
    );
    let mut seed = [0.5, 0.0, 0.0];
    assert!(
        compiled
            .call_selected_programs_committing(
                &[0, 1],
                (&[], &[0.0], 0.0),
                &mut seed,
                &[],
                &mut count
            )
            .is_err()
    );
    assert!(
        compiled
            .call_selected_programs_committing(
                &[2, 3],
                (&[3.0], &[0.0], 0.0),
                &mut seed,
                &[],
                &mut count
            )
            .is_err()
    );
    assert_eq!(compiled.jit.program_call_count(), calls);
    assert_eq!(committed, 0);
}
