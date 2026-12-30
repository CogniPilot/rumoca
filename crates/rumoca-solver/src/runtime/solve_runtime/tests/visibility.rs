use super::*;

#[test]
fn visible_discrete_sources_follow_prefixes_and_the_current_parameter_snapshot() {
    let model = crate::fixture_layout::with_visible_expressions(
        solve::SolveModel {
            problem: solve::SolveProblem {
                layout: solve::VarLayout::from_parts(Default::default(), 0, 5),
                solve_layout: solve::SolveLayout {
                    parameter_count: 1,
                    compiled_parameter_len: 5,
                    input_scalar_names: ["drive".to_owned()].into_iter().collect(),
                    discrete_real_scalar_names: vec!["sampled".to_owned()],
                    discrete_valued_scalar_names: vec!["enabled".to_owned(), "count".to_owned()],
                    ..Default::default()
                },
                ..Default::default()
            },
            ..Default::default()
        },
        vec!["enabled".to_owned(), "count".to_owned()],
        solve::ScalarProgramBlock::default(),
        Vec::new(),
    );
    let runtime = SolveRuntime::new_fixture(&model).expect("visible storage is in bounds");
    let requested = vec![
        "count".to_owned(),
        "missing".to_owned(),
        "enabled".to_owned(),
    ];
    // Distinct prefix sentinels detect accidental parameter/input/Real routing.
    let mut parameters = vec![17.0, 19.0, 23.0, 0.0, 7.0];
    let first = runtime
        .visible_values_for_names(&[], &parameters, 0.0, &requested)
        .expect("the initial discrete-value snapshot is visible");
    assert_eq!(
        first.keys().map(String::as_str).collect::<Vec<_>>(),
        ["count", "enabled"]
    );
    assert_eq!(first["count"], 7.0);
    assert_eq!(first["enabled"], 0.0);
    parameters[3] = 1.0;
    parameters[4] = -3.0;
    let next = runtime
        .visible_values_for_names(&[], &parameters, 0.1, &requested)
        .expect("a later snapshot reads the updated discrete lanes");
    assert_eq!(next["count"], -3.0);
    assert_eq!(next["enabled"], 1.0);
    assert!(!next.contains_key("missing"));
}

#[test]
fn visible_values_for_names_preserves_requested_order() {
    let model = crate::fixture_layout::with_visible_expressions(
        solve::SolveModel {
            ..Default::default()
        },
        vec!["b".to_string(), "a".to_string()],
        spanned_block(
            vec![const_visible_value_row(2.0), const_visible_value_row(1.0)],
            "visible_values.mo",
        ),
        Vec::new(),
    );
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let names = vec!["a".to_string(), "missing".to_string(), "b".to_string()];

    let values = runtime
        .visible_values_for_names(&[], &[], 0.0, &names)
        .expect("visible values should evaluate");

    assert_eq!(
        values.keys().cloned().collect::<Vec<_>>(),
        vec!["a".to_string(), "b".to_string()]
    );
    assert_eq!(values.get("a"), Some(&1.0));
    assert_eq!(values.get("b"), Some(&2.0));
}

#[test]
fn visible_values_fast_path_reads_direct_sources() {
    let model = crate::fixture_layout::with_visible_expressions(
        solve::SolveModel {
            ..Default::default()
        },
        vec!["y2".to_string(), "p1".to_string(), "time".to_string()],
        spanned_block(
            vec![
                direct_y_visible_value_row(1),
                direct_param_visible_value_row(0),
                direct_time_visible_value_row(),
            ],
            "visible_fast_path.mo",
        ),
        Vec::new(),
    );
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");

    let values = runtime
        .visible_values(&[10.0, 20.0], &[3.5], 4.25)
        .expect("direct visible values should evaluate");

    assert_eq!(values, vec![20.0, 3.5, 4.25]);
}

#[test]
fn visible_runs_preserve_scalar_order_and_the_first_missing_source() {
    // The parameter indices continue the state indices across a storage
    // boundary. Neither a gap, a repetition nor an expression joins runs.
    let mut rows: Vec<_> = (1..=10).map(direct_y_visible_value_row).collect();
    rows.extend((11..=18).map(direct_param_visible_value_row));
    rows.extend([
        direct_time_visible_value_row(),
        direct_y_visible_value_row(0),
        direct_y_visible_value_row(0),
        direct_y_visible_value_row(1),
        positive_sum_residual_row(),
        direct_y_visible_value_row(2),
        direct_param_visible_value_row(1),
        direct_param_visible_value_row(2),
    ]);
    let source = rumoca_core::SourceId::from_source_name("runs.mo");
    let spans: Vec<_> = (1..=rows.len())
        .map(|start| rumoca_core::Span::from_offsets(source, start, start + 1))
        .collect();
    let names: Vec<_> = (0..rows.len()).map(|i| format!("v{i}")).collect();
    let model = crate::fixture_layout::with_visible_expressions(
        solve::SolveModel::default(),
        names.clone(),
        solve::ScalarProgramBlock::with_program_spans(rows, spans).unwrap(),
        Vec::new(),
    );
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let mut y: [f64; 20] = std::array::from_fn(|i| i as f64 + 3.0);
    y[1] = -0.0;
    y[2] = f64::from_bits(1);
    let p: [f64; 19] = std::array::from_fn(|i| i as f64 + 100.0);
    let (part, extent) = selected_visible_bits(&runtime, &y[..3], &["v1", "v0", "v1"]).unwrap();
    assert_eq!(part, [Some(1), Some((-0.0f64).to_bits()), Some(1)]);
    assert_eq!(extent, names.len());
    let error = runtime.visible_values(&y[..3], &p[..4], 12.0).unwrap_err();
    assert!(error.to_string().contains("missing y[3]"), "{error}");
    assert_eq!(
        error.source_span(),
        Some(rumoca_core::Span::from_offsets(source, 3, 4))
    );
    for n in 0..=y.len() {
        for m in 0..=p.len() {
            let actual = runtime.visible_values(&y[..n], &p[..m], 12.0);
            let scalar = runtime.visible_values_for_names(&y[..n], &p[..m], 12.0, &names);
            match (actual, scalar) {
                (Ok(full), Ok(each)) => assert_eq!(
                    full.iter().map(|v| v.to_bits()).collect::<Vec<_>>(),
                    each.values().map(|v| v.to_bits()).collect::<Vec<_>>()
                ),
                (Err(full), Err(each)) => {
                    assert_eq!(full.source_span(), each.source_span());
                    assert!(full.source_span().is_some());
                }
                _ => panic!("disagreeing visible reads for {n} solver and {m} parameter slots"),
            }
        }
    }
}

#[test]
fn visible_values_mixed_plan_keeps_expression_rows() {
    let model = crate::fixture_layout::with_visible_expressions(
        solve::SolveModel {
            ..Default::default()
        },
        vec!["y2".to_string(), "computed".to_string()],
        spanned_block(
            vec![direct_y_visible_value_row(1), positive_sum_residual_row()],
            "visible_mixed_plan.mo",
        ),
        Vec::new(),
    );
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");

    let values = runtime
        .visible_values(&[10.0, 20.0], &[], 0.0)
        .expect("mixed visible values should evaluate");

    assert_eq!(values, vec![20.0, 30.0]);
}

/// One direct state read, `y[0] + y[1]` issued twice, and `y[2] + y[1]`
/// between the two.
fn duplicate_expression_visible_model() -> solve::SolveModel {
    let mut different_sum = positive_sum_residual_row();
    let solve::LinearOp::LoadY { index, .. } = &mut different_sum[0] else {
        unreachable!("sum fixture begins with a state load")
    };
    *index = 2;
    crate::fixture_layout::with_visible_expressions(
        solve::SolveModel {
            ..Default::default()
        },
        vec![
            "y2".to_string(),
            "computed_a".to_string(),
            "computed_different".to_string(),
            "computed_b".to_string(),
        ],
        spanned_block(
            vec![
                direct_y_visible_value_row(1),
                positive_sum_residual_row(),
                different_sum,
                positive_sum_residual_row(),
            ],
            "visible_duplicate_expressions.mo",
        ),
        Vec::new(),
    )
}

fn selected_visible_bits(
    runtime: &SolveRuntime,
    y: &[f64],
    names: &[&str],
) -> Result<(Vec<Option<u64>>, usize), RuntimeSolveError> {
    let mut selected = vec![Some(f64::NAN)];
    let extent = runtime.visible_values_selected(y, &[], 0.0, names, &mut selected)?;
    let bits = selected
        .iter()
        .map(|value| value.map(f64::to_bits))
        .collect();
    Ok((bits, extent))
}

#[test]
fn selected_values_follow_changed_coordinates_and_in_place_name_edits() {
    let model = duplicate_expression_visible_model();
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let mut names = ["computed_b", "y2", "missing", "computed_b"];
    for y in [[0.1, 0.2, 0.7], [0.8, 0.9, 0.1]] {
        let full = runtime.visible_values(&y, &[], 0.0).unwrap();
        let val = |index: usize| Some(full[index].to_bits());
        let (actual, _) = selected_visible_bits(&runtime, &y, &names).unwrap();
        assert_eq!(actual, [val(3), val(0), None, val(3)]);
    }
    names.swap(1, 2);
    names[0] = "computed_different";
    let y = [0.2, -0.1, 0.71];
    let full = runtime.visible_values(&y, &[], 0.0).unwrap();
    let val = |index: usize| Some(full[index].to_bits());
    let (actual, _) = selected_visible_bits(&runtime, &y, &names).unwrap();
    assert_eq!(actual, [val(2), None, val(0), val(3)]);
}

#[test]
fn selected_visible_values_equal_the_full_read_bit_for_bit() {
    let model = duplicate_expression_visible_model();
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let y = [0.1, 0.2, 0.7];
    let full = runtime
        .visible_values(&y, &[], 0.0)
        .expect("the full read evaluates");
    let output = |index: usize| Some(full[index].to_bits());

    // A copy without its group's source row, repeats, and an unknown name.
    let names = [
        "computed_b",
        "y2",
        "missing",
        "computed_different",
        "computed_b",
        "computed_a",
    ];
    assert_eq!(
        selected_visible_bits(&runtime, &y, &names).expect("the selected read evaluates"),
        (
            vec![output(3), output(0), None, output(2), output(3), output(1)],
            full.len()
        )
    );
    assert_eq!(
        selected_visible_bits(&runtime, &y, &["computed_b"]).unwrap(),
        (vec![output(1)], full.len()),
        "a copy takes the value of the row it copies"
    );
    assert_eq!(
        selected_visible_bits(&runtime, &y, &[]).unwrap(),
        (Vec::new(), full.len())
    );
}

/// Which rows a read evaluates is observable without instrumentation: a row
/// whose parameter is missing fails any read that evaluates it.
#[test]
fn a_selected_read_evaluates_only_the_rows_it_names() {
    let model = crate::fixture_layout::with_visible_expressions(
        solve::SolveModel {
            problem: solve::SolveProblem {
                solve_layout: solve::SolveLayout {
                    parameter_count: 2,
                    ..Default::default()
                },
                ..Default::default()
            },
            parameters: vec![2.5, 9.0].into(),
            ..Default::default()
        },
        ["y2", "computed_a", "indexed", "computed_b"]
            .map(String::from)
            .to_vec(),
        spanned_block(
            vec![
                direct_y_visible_value_row(1),
                positive_sum_residual_row(),
                indexed_param_root_row(),
                positive_sum_residual_row(),
            ],
            "visible_selected_rows.mo",
        ),
        Vec::new(),
    );
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let y = [10.0, 20.0];
    let full = runtime
        .visible_values(&y, &[2.5, 9.0], 0.0)
        .expect("every row evaluates when its parameter is supplied");
    assert_eq!((full[0], full[1], full[3]), (20.0, 30.0, 30.0));
    // Only the expression row `indexed` reads a parameter, and this point
    // supplies none.
    assert!(
        runtime.visible_values(&y, &[], 0.0).is_err(),
        "the full read evaluates every expression row"
    );

    let (selected, extent) =
        selected_visible_bits(&runtime, &y, &["computed_b", "y2", "computed_a"])
            .expect("no requested output needs a parameter");
    let thirty = Some(30.0_f64.to_bits());
    assert_eq!(selected, [thirty, Some(20.0_f64.to_bits()), thirty]);
    assert_eq!(extent, 4);
    assert!(
        selected_visible_bits(&runtime, &y, &["y2", "indexed"]).is_err(),
        "a requested expression row is still evaluated"
    );
    assert!(
        selected_visible_bits(&runtime, &[10.0], &["y2"]).is_err(),
        "and so is a requested direct source"
    );
}

#[test]
fn visible_value_plan_deduplicates_equal_expression_rows() {
    let model = duplicate_expression_visible_model();
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let plan = runtime
        .scalar_execution()
        .unwrap()
        .scalar
        .visible_value_plan
        .as_ref()
        .expect("visible value plan should build");

    assert_eq!(plan.expression_rows, vec![1, 2]);
    assert_eq!(plan.expression_groups.len(), 2);
    assert_eq!(plan.expression_groups[0].row_index, 1);
    assert_eq!(plan.expression_groups[0].output_indices, vec![1, 3]);
    assert_eq!(plan.expression_groups[1].row_index, 2);
    assert_eq!(plan.expression_groups[1].output_indices, vec![2]);

    let values = runtime
        .visible_values(&[10.0, 20.0, 40.0], &[], 0.0)
        .expect("deduplicated visible values should evaluate");

    assert_eq!(values, vec![20.0, 30.0, 60.0, 30.0]);
}

#[test]
fn root_condition_plan_keeps_full_values_but_neutralizes_search_roots() {
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            events: solve::SolveEventPartition {
                root_conditions: spanned_block(
                    vec![
                        constant_expression_root_row(),
                        param_minus_time_root_row(0),
                        direct_param_visible_value_row(1),
                        indexed_param_root_row(),
                        time_plus_one_root_row(),
                    ],
                    "root_plan.mo",
                ),
                root_relation_memory_targets: vec![None; 5],
                root_zero_domains: vec![solve::RootZeroDomain::Previous; 5],
                ..Default::default()
            },
            // Both parameters are declared, so neither is an external input.
            solve_layout: solve::SolveLayout {
                parameter_count: 2,
                ..Default::default()
            },
            ..Default::default()
        },
        parameters: vec![2.5, 9.0].into(),
        ..Default::default()
    };
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let plan = runtime
        .scalar_execution()
        .unwrap()
        .scalar
        .root_condition_plan
        .as_ref()
        .expect("root condition plan should build");

    assert_eq!(plan.evaluated.outputs(), vec![0, 2, 3, 4]);
    assert_eq!(plan.search_rows, vec![4]);

    let full = runtime
        .eval_root_conditions_from_solver_y(1.0, &[], &model.parameters)
        .expect("full root values should evaluate");
    assert_eq!(full, vec![5.0, 1.5, 9.0, 9.0, 2.0]);

    let mut search = vec![0.0; 5];
    runtime
        .eval_root_search_conditions_into(1.0, &[], &model.parameters, 1.0e-12, 1, &mut search)
        .expect("search root values should evaluate");
    assert_eq!(search, vec![1.0, 1.0, 1.0, 1.0, 2.0]);
}

#[test]
fn root_condition_plan_preserves_grouped_output_ownership() {
    let grouped_static = vec![
        solve::LinearOp::LoadP { dst: 0, index: 0 },
        solve::LinearOp::Const { dst: 1, value: 1.0 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 0 },
        solve::LinearOp::StoreOutput { src: 2 },
    ];
    let grouped_dynamic = vec![
        solve::LinearOp::LoadY { dst: 0, index: 0 },
        solve::LinearOp::Const { dst: 1, value: 2.0 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 0 },
        solve::LinearOp::StoreOutput { src: 2 },
    ];
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1),
                vec!["state".to_owned()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,

                parameter_count: 1,
                compiled_parameter_len: 1,
                ..Default::default()
            },
            events: solve::SolveEventPartition {
                root_conditions: spanned_block(
                    vec![grouped_static, grouped_dynamic],
                    "grouped_root_plan.mo",
                ),
                root_relation_memory_targets: vec![None; 4],
                root_zero_domains: vec![solve::RootZeroDomain::Previous; 4],
                ..Default::default()
            },
            ..Default::default()
        },
        parameters: vec![3.0].into(),
        initial_y: vec![4.0].into(),
        ..Default::default()
    };
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let plan = runtime
        .scalar_execution()
        .unwrap()
        .scalar
        .root_condition_plan
        .as_ref()
        .expect("grouped root condition plan should build");

    assert_eq!(plan.evaluated.outputs(), vec![0, 1, 2, 3]);
    assert_eq!(plan.search_rows, vec![2, 3]);
    assert_eq!(
        runtime
            .eval_root_conditions_from_solver_y(0.0, &[4.0], &model.parameters)
            .expect("full grouped roots should evaluate"),
        vec![3.0, 4.0, 4.0, 8.0]
    );
    let mut search = vec![0.0; 4];
    runtime
        .eval_root_search_conditions_into(0.0, &[4.0], &model.parameters, 1.0e-12, 1, &mut search)
        .expect("grouped search roots should evaluate");
    assert_eq!(search, vec![1.0, 1.0, 4.0, 8.0]);
}

#[test]
fn initial_event_commits_delay_left_limit_before_the_synthetic_right_limit() {
    let delay = spanned_block(
        vec![vec![
            solve::LinearOp::Const { dst: 0, value: 0.2 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]],
        "initial_event_delay.mo",
    );
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            solve_layout: solve::SolveLayout {
                parameter_count: 2,
                compiled_parameter_len: 2,
                ..Default::default()
            },
            events: solve::SolveEventPartition {
                scheduled_time_events: vec![0.0],
                delays: solve::SolveDelayPartition {
                    source_rhs: spanned_block(
                        vec![vec![
                            solve::LinearOp::LoadP { dst: 0, index: 0 },
                            solve::LinearOp::StoreOutput { src: 0 },
                        ]],
                        "initial_event_delay.mo",
                    ),
                    delay_time_rhs: delay.clone(),
                    delay_max_rhs: delay,
                    value_parameter_indices: vec![1],
                    source_is_discrete: vec![false],
                },
                ..Default::default()
            },
            ..Default::default()
        },
        parameters: vec![1.0, 0.0].into(),
        ..Default::default()
    };
    let runtime = SolveRuntime::new_fixture(&model).expect("delay runtime should prepare");
    let mut p = model.parameters.to_vec();
    runtime
        .initialize_delay_history(0.0, &[], &mut p)
        .expect("delay history should initialize");
    let event_pre_p = p.clone();

    let outcome = runtime
        .apply_projected_initial_event_boundary(
            ProjectedInitialEventInput {
                y: &mut [],
                p: &mut p,
                t_start: 0.0,
                t_end: 1.0,
                tol: 1.0e-9,
                event_pre_y: &[],
                event_pre_p: &event_pre_p,
                max_iters: 8,
                dynamic_event: None,
            },
            |y, p, t| {
                let before = p.to_vec();
                if t > 0.0 {
                    p[0] = 2.0;
                }
                runtime.refresh_delay_values(t, y, p)?;
                Ok(p != before.as_slice())
            },
        )
        .expect("initial event boundary should settle");

    assert!(outcome.final_t > 0.0);
    assert_eq!(p[0], 2.0, "the right-limit source update must apply");
    assert_eq!(
        p[1], 1.0,
        "the delayed right limit must read the accepted event-time source"
    );
}

#[test]
fn initial_event_advances_pre_memory_before_the_synthetic_right_limit() {
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            solve_layout: solve::SolveLayout {
                parameter_count: 3,
                compiled_parameter_len: 3,
                pre_param_bindings: vec![solve::PreParamBinding {
                    dest_p_index: 1,
                    source: solve::PreParamSource::P { index: 0 },
                    clock_schedule: None,
                }],
                ..Default::default()
            },
            events: solve::SolveEventPartition {
                scheduled_time_events: vec![0.0],
                ..Default::default()
            },
            ..Default::default()
        },
        // p[0] is the converged current value, p[1] is its lowered pre slot,
        // and p[2] records what the post-event projection observed.
        parameters: vec![2.0, 1.0, 0.0].into(),
        ..Default::default()
    };
    let runtime = SolveRuntime::new_fixture(&model).expect("runtime should prepare");
    let mut p = model.parameters.to_vec();
    let event_pre_p = p.clone();

    let outcome = runtime
        .apply_projected_initial_event_boundary(
            ProjectedInitialEventInput {
                y: &mut [],
                p: &mut p,
                t_start: 0.0,
                t_end: 1.0,
                tol: 1.0e-9,
                event_pre_y: &[],
                event_pre_p: &event_pre_p,
                max_iters: 8,
                dynamic_event: None,
            },
            |_, p, t| {
                if t > 0.0 {
                    p[2] = p[1];
                }
                Ok(false)
            },
        )
        .expect("initial event boundary should settle");

    assert!(outcome.final_t > 0.0);
    assert_eq!(p[1], 2.0, "the pre slot must advance after event iteration");
    assert_eq!(
        p[2], 2.0,
        "the synthetic right limit must observe advanced pre memory"
    );
}

#[test]
fn phase_zero_clock_tick_executes_once_after_initialization() {
    let schedule = solve::PeriodicEventSchedule::new(
        rumoca_core::ClockLattice::from_seconds(0.1, 0.0).expect("positive phase-zero lattice"),
    )
    .expect("phase-zero schedule");
    let clocks = solve::SolveClockPartition {
        periodic_event_schedules: vec![schedule.clone()],
        activation_parameter_indices: vec![2],
    };
    let owner = clocks
        .periodic_clock_id(0)
        .expect("inserted clock has a typed identity");
    let model = crate::fixture_layout::with_visible_expressions(
        solve::SolveModel {
            problem: solve::SolveProblem {
                solve_layout: solve::SolveLayout {
                    parameter_count: 3,
                    compiled_parameter_len: 3,
                    pre_param_bindings: vec![solve::PreParamBinding {
                        dest_p_index: 1,
                        source: solve::PreParamSource::P { index: 0 },
                        clock_schedule: Some(schedule),
                    }],
                    ..Default::default()
                },
                clocks,
                discrete: solve::DiscreteSolveSystem {
                    rhs: spanned_block(
                        vec![vec![
                            solve::LinearOp::LoadP { dst: 0, index: 1 },
                            solve::LinearOp::Const { dst: 1, value: 1.0 },
                            solve::LinearOp::Binary {
                                dst: 2,
                                op: solve::BinaryOp::Add,
                                lhs: 0,
                                rhs: 1,
                            },
                            solve::LinearOp::StoreOutput { src: 2 },
                        ]],
                        "phase_zero_clock_tick.mo",
                    ),
                    update_targets: vec![solve::scalar_slot_p(0)],
                    row_roles: vec![solve::DiscreteRowRole::Equation],
                    pre_modes: vec![solve::DiscreteEventPreMode::EventEntry],
                    observation_refresh: vec![false],
                    integrator_history_effects: vec![solve::IntegratorHistoryEffect::Preserve],
                    clock_owners: vec![Some(owner)],
                    // SOLVE-C57: every clock-owned producer carries its issued
                    // same-tick step; construction validates exact coverage.
                    clock_partition_order: vec![solve::ClockPartitionStep::ScalarRows {
                        start_row: 0,
                        count: 1,
                    }],
                    ..Default::default()
                },
                ..Default::default()
            },
            parameters: vec![0.0, 0.0, 0.0].into(),

            ..Default::default()
        },
        vec!["counter".to_string()],
        spanned_block(
            vec![direct_param_visible_value_row(0)],
            "phase_zero_clock_tick_visible.mo",
        ),
        Vec::new(),
    );
    let runtime = SolveRuntime::new_fixture(&model).expect("clock fixture should prepare");
    let mut p = model.parameters.to_vec();
    let event_pre_p = p.clone();

    let outcome = runtime
        .apply_projected_initial_event_boundary(
            ProjectedInitialEventInput {
                y: &mut [],
                p: &mut p,
                t_start: 0.0,
                t_end: 0.1,
                tol: 1.0e-9,
                event_pre_y: &[],
                event_pre_p: &event_pre_p,
                max_iters: 8,
                dynamic_event: None,
            },
            |_, _, _| Ok(false),
        )
        .expect("initial event and coincident tick should settle");

    assert_eq!(p[0], 1.0, "the first clock tick must execute exactly once");
    assert_eq!(outcome.observations.len(), 2);
    assert_eq!(outcome.observations[0].t, 0.0);
    assert_eq!(outcome.observations[1].t, 0.0);
    assert_eq!(outcome.observations[0].p[0], 0.0);
    assert_eq!(outcome.observations[1].p[0], 1.0);
}

#[test]
fn root_evaluation_rejects_non_finite_surfaces() {
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            events: solve::SolveEventPartition {
                root_conditions: spanned_block(
                    vec![vec![
                        solve::LinearOp::Const {
                            dst: 0,
                            value: f64::NAN,
                        },
                        solve::LinearOp::StoreOutput { src: 0 },
                    ]],
                    "nonfinite_root.mo",
                ),
                root_relation_memory_targets: vec![None],
                root_zero_domains: vec![solve::RootZeroDomain::Previous],
                ..Default::default()
            },
            ..Default::default()
        },
        ..Default::default()
    };
    let runtime = SolveRuntime::new_fixture(&model).expect("root runtime should prepare");

    let error = runtime
        .eval_root_conditions_from_solver_y(0.0, &[], &[])
        .expect_err("non-finite root surfaces must fail before solver localization");
    assert!(
        error.to_string().contains("non-finite value NaN"),
        "{error}"
    );
}

#[test]
fn root_condition_plan_neutralizes_parameter_static_algebraic_outputs() {
    let model = algebraic_output_root_model(assignment_residual_row());
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let plan = runtime
        .scalar_execution()
        .unwrap()
        .scalar
        .root_condition_plan
        .as_ref()
        .expect("root condition plan should build");

    assert_eq!(plan.evaluated.outputs(), vec![0]);
    assert!(plan.search_rows.is_empty());

    let full = runtime
        .eval_root_conditions_from_solver_y(0.0, &[0.0, 2.0], &[])
        .expect("full root value should evaluate");
    assert_eq!(full, vec![2.0]);

    let mut search = vec![0.0];
    runtime
        .eval_root_search_conditions_into(0.0, &[0.0], &[], 1.0e-12, 1, &mut search)
        .expect("search root value should evaluate");
    assert_eq!(search, vec![1.0]);
}

#[test]
fn root_condition_plan_keeps_state_dependent_algebraic_outputs_dynamic() {
    let model = algebraic_output_root_model(add_assignment_residual_row(1, 0, 1.0));
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let plan = runtime
        .scalar_execution()
        .unwrap()
        .scalar
        .root_condition_plan
        .as_ref()
        .expect("root condition plan should build");

    assert_eq!(plan.evaluated.outputs(), vec![0]);
    assert_eq!(plan.search_rows, vec![0]);

    let mut search = vec![0.0];
    runtime
        .eval_root_search_conditions_into(0.0, &[3.0], &[], 1.0e-12, 1, &mut search)
        .expect("search root value should evaluate");
    assert_eq!(search, vec![4.0]);
}

#[test]
fn a_root_probe_reconstructs_the_selected_branch_without_committing_a_trial_guess() {
    use solve::BinaryOp::{Mul, Sub};
    use solve::LinearOp::{Binary, Const, LoadSeed, LoadY, StoreOutput};
    // The declared start selects the positive root of y² = x. The integrator
    // can be on the other branch when it asks for an interior indicator.
    let mut model = algebraic_output_root_model(nonlinear_target_residual_row(1, 0));
    let tangent = vec![
        LoadY { dst: 0, index: 1 },
        LoadSeed { dst: 1, index: 1 },
        Const { dst: 2, value: 2.0 },
        Binary {
            dst: 3,
            op: Mul,
            lhs: 0,
            rhs: 1,
        },
        Binary {
            dst: 4,
            op: Mul,
            lhs: 2,
            rhs: 3,
        },
        LoadSeed { dst: 5, index: 0 },
        Binary {
            dst: 6,
            op: Sub,
            lhs: 4,
            rhs: 5,
        },
        StoreOutput { src: 6 },
    ];
    set_test_implicit_jvp(
        &mut model,
        vec![affine_seed_row(&[]), tangent],
        "root_probe.mo",
    );
    derive_test_structural_artifacts(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let execution = runtime.scalar_execution().unwrap();
    let mut indicator = [0.0];
    for branch in [-1.0, 1.0, -1.0] {
        let seed = [4.0, branch * 2.0];
        execution
            .eval_root_search_conditions_from_seed_into(
                0.0,
                (&[9.0], &seed),
                &[],
                1e-12,
                32,
                &mut indicator,
            )
            .unwrap();
        assert!((indicator[0] - branch * 3.0).abs() < 1e-10, "{indicator:?}");
    }
}

#[test]
fn parameter_static_refresh_cache_invalidates_with_parameter_snapshot() {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1),
                vec!["state".to_string(), "static_output".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                parameter_count: 1,
                compiled_parameter_len: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        parameter_assignment_residual_row(1, 0),
                    ],
                    "parameter_static_refresh.mo",
                )),
                implicit_row_targets: (vec![None, Some(solve::scalar_slot_y(1))]).into(),
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0, 0.0].into(),
        parameters: vec![2.0].into(),
        ..Default::default()
    };
    set_causal_test_projection_plan(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    assert_eq!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .static_causal_seed_rows
            .len(),
        1
    );
    assert!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .dynamic_causal_seed_rows
            .is_empty()
    );

    let mut solver_y = model.initial_y.to_vec();
    runtime
        .refresh_algebraic_and_output_slots(0.0, &mut solver_y, &[2.0], 1.0e-12, 4)
        .expect("first static refresh should populate the cache");
    assert_eq!(solver_y[1], 2.0);

    solver_y[1] = 99.0;
    runtime
        .refresh_algebraic_and_output_slots(1.0, &mut solver_y, &[2.0], 1.0e-12, 4)
        .expect("unchanged parameters should restore the cached value");
    assert_eq!(solver_y[1], 2.0);

    runtime
        .refresh_algebraic_and_output_slots(1.0, &mut solver_y, &[3.0], 1.0e-12, 4)
        .expect("changed parameters should invalidate and recompute the value");
    assert_eq!(solver_y[1], 3.0);
}

fn algebraic_output_root_model(implicit_row: Vec<solve::LinearOp>) -> solve::SolveModel {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["state".to_string(), "output".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![derivative_placeholder_row(0), implicit_row],
                    "algebraic_output_root.mo",
                )),
                implicit_row_targets: (vec![None, Some(solve::scalar_slot_y(1))]).into(),
                ..Default::default()
            },
            events: solve::SolveEventPartition {
                root_conditions: spanned_block(
                    vec![direct_y_visible_value_row(1)],
                    "algebraic_output_root.mo",
                ),
                root_relation_memory_targets: vec![None],
                root_zero_domains: vec![solve::RootZeroDomain::Previous],
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0, 2.0].into(),
        ..Default::default()
    };
    set_complete_test_projection_plan(&mut model);
    model
}

#[test]
fn visible_value_runtime_errors_keep_row_span() {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("visible.mo"),
        4,
        9,
    );
    let model = crate::fixture_layout::with_visible_expressions(
        solve::SolveModel {
            ..Default::default()
        },
        vec!["x".to_string()],
        solve::ScalarProgramBlock::with_source_span(
            vec![derivative_placeholder_row(0)],
            span.require_provenance("visible-value runtime fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture program is computable"),
        Vec::new(),
    );
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");

    let names = vec!["x".to_string()];
    let err = runtime
        .visible_values_for_names(&[], &[], 0.0, &names)
        .expect_err("missing input should fail visible row evaluation");

    assert_eq!(err.source_span(), Some(span));
    assert!(
        err.to_string().contains("missing y[0]"),
        "error should explain the missing visible input: {err}"
    );
}

fn unowned_sample_counter_program() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadP { dst: 0, index: 1 },
        solve::LinearOp::Const { dst: 1, value: 1.0 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::LoadP { dst: 3, index: 2 },
        solve::LinearOp::LoadP { dst: 4, index: 3 },
        solve::LinearOp::Unary {
            dst: 5,
            op: solve::UnaryOp::Not,
            arg: 4,
        },
        solve::LinearOp::Binary {
            dst: 6,
            op: solve::BinaryOp::And,
            lhs: 3,
            rhs: 5,
        },
        // Match the checked when producer's inactive fallback: hold the
        // current target, not pre(counter). The pulse buffer settles inside
        // this event pass after the increment has already been published.
        solve::LinearOp::LoadP { dst: 8, index: 0 },
        solve::LinearOp::Select {
            dst: 7,
            cond: 6,
            if_true: 2,
            if_false: 8,
        },
        solve::LinearOp::StoreOutput { src: 7 },
    ]
}

fn unowned_zero_phase_sample_model() -> solve::SolveModel {
    let schedule = solve::PeriodicEventSchedule::new(
        rumoca_core::ClockLattice::from_seconds(0.1, 0.0).unwrap(),
    )
    .unwrap();
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: solve::VarLayout::from_parts(Default::default(), 0, 4),
            solve_layout: solve::SolveLayout {
                compiled_parameter_len: 4,
                discrete_valued_scalar_names: vec!["counter".to_owned()],
                variable_storage_runs: vec![solve::SolveVariableStorageRun {
                    base: solve::scalar_slot_p(0),
                    scalar_count: 1,
                    role: solve::SolveVariableStorageRole::DiscreteValue,
                    value_kind: solve::SolveVariableValueKind::Integer,
                }],
                variable_declarations: vec![solve::SolveVariableDeclaration::new(
                    solve::SolveVariableStorageRole::DiscreteValue,
                    solve::SolveVariableValueKind::Integer,
                )],
                pre_param_bindings: vec![solve::PreParamBinding {
                    dest_p_index: 1,
                    source: solve::PreParamSource::P { index: 0 },
                    clock_schedule: None,
                }],
                ..Default::default()
            },
            clocks: solve::SolveClockPartition {
                periodic_event_schedules: vec![schedule],
                activation_parameter_indices: vec![2],
            },
            discrete: solve::DiscreteSolveSystem {
                // The checked iteration owner advances the ordinary pre lane
                // between passes; a raw binding without its run cannot do so.
                event_iteration_plan: solve::EventIterationPlan::new(vec![
                    solve::EventIterationRun {
                        variable: 0,
                        pre_binding_start: 0,
                        owner: solve::EventIterationOwner::ScalarRows { start_row: 0 },
                    },
                ]),
                rhs: spanned_block(
                    vec![
                        unowned_sample_counter_program(),
                        vec![
                            solve::LinearOp::LoadP { dst: 0, index: 2 },
                            solve::LinearOp::StoreOutput { src: 0 },
                        ],
                    ],
                    "unowned_zero_phase_sample.mo",
                ),
                update_targets: vec![solve::scalar_slot_p(0), solve::scalar_slot_p(3)],
                row_roles: vec![
                    solve::DiscreteRowRole::Equation,
                    solve::DiscreteRowRole::PulseConditionMemory,
                ],
                pre_modes: vec![
                    solve::DiscreteEventPreMode::EventEntry,
                    solve::DiscreteEventPreMode::FollowCurrent,
                ],
                observation_refresh: vec![false, false],
                integrator_history_effects: vec![solve::IntegratorHistoryEffect::Preserve; 2],
                clock_owners: vec![None, None],
                ..Default::default()
            },
            events: solve::SolveEventPartition {
                condition_memory_parameter_indices: vec![3],
                ..Default::default()
            },
            ..Default::default()
        },
        parameters: vec![0.0; 4].into(),
        ..Default::default()
    };
    crate::fixture_layout::with_visible_expressions(
        model,
        vec!["counter".to_owned()],
        spanned_block(
            vec![direct_param_visible_value_row(0)],
            "unowned_zero_phase_visible.mo",
        ),
        Vec::new(),
    )
}

#[test]
fn phase_zero_unowned_sample_waits_for_its_single_post_initial_tick() {
    let model = unowned_zero_phase_sample_model();
    assert_eq!(
        model.problem.solve_layout.initial_event_parameter_index,
        None
    );
    let runtime = SolveRuntime::new_fixture(&model).expect("unowned sample fixture prepares");
    let mut p = model.parameters.to_vec();
    let event_pre_p = p.clone();
    let outcome = runtime
        .apply_projected_initial_event_boundary(
            ProjectedInitialEventInput {
                y: &mut [],
                p: &mut p,
                t_start: 0.0,
                t_end: 0.2,
                tol: 1e-9,
                event_pre_y: &[],
                event_pre_p: &event_pre_p,
                max_iters: 8,
                dynamic_event: None,
            },
            |_, _, _| Ok(false),
        )
        .expect("initialization and the first sample tick settle");
    assert_eq!(outcome.final_t, 0.0);
    assert_eq!(outcome.observations.len(), 2);
    assert_eq!(
        outcome.observations[0].p[0], 0.0,
        "sample is inactive during initialization"
    );
    assert_eq!(
        outcome.observations[1].p[0], 1.0,
        "exactly one post-initial sample tick"
    );
    assert_eq!(p[0], 1.0);
    assert_eq!(p[3], 0.0, "the completed sample pulse is rearmed");
    let action = runtime
        .apply_projected_post_initial_event_update(
            ProjectedPostInitialEventInput {
                y: &mut [],
                p: &mut p,
                t: 0.1,
                tol: 1e-9,
                max_iters: 8,
                row_filter: EventUpdateRowFilter::All,
            },
            |_, _| Ok(false),
        )
        .expect("next periodic tick settles");
    assert_eq!(action, EventActionOutcome::Continue);
    assert_eq!(
        p[0], 2.0,
        "one further tick, not a permanently disabled sample"
    );
    assert_eq!(p[3], 0.0);
}
