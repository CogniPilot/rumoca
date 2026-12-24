use super::*;

fn two_ranges() -> solve::SolveModel {
    history_model(&[(0, 8, 2), (4, 6, 2)])
}

fn history_model(spans: &[(usize, usize, usize)]) -> solve::SolveModel {
    let mut model = solve::SolveModel::default();
    for &(current, destination, count) in spans {
        let variable = model.problem.solve_layout.variable_storage_runs.len();
        let pre_binding_start = model.problem.solve_layout.pre_param_bindings.len();
        model
            .problem
            .solve_layout
            .variable_storage_runs
            .push(solve::SolveVariableStorageRun {
                base: solve::scalar_slot_p(current),
                scalar_count: count,
                role: solve::SolveVariableStorageRole::DiscreteReal,
                value_kind: solve::SolveVariableValueKind::Real,
            });
        for offset in 0..count {
            model
                .problem
                .solve_layout
                .pre_param_bindings
                .push(solve::PreParamBinding {
                    dest_p_index: destination + offset,
                    source: solve::PreParamSource::P {
                        index: current + offset,
                    },
                    clock_schedule: None,
                });
        }
        model.problem.discrete.clock_owners.push(None);
        model
            .problem
            .discrete
            .event_iteration_plan
            .runs
            .push(solve::EventIterationRun {
                variable,
                pre_binding_start,
                owner: solve::EventIterationOwner::ScalarRows {
                    start_row: variable,
                },
            });
    }
    model
}

#[test]
fn in_place_advance_matches_snapshot_with_reverse_destination_order() {
    let model = history_model(&[(0, 24, 2), (26, 4, 20)]);
    let mut params = [1.0; 46];
    params[0] = 3.0;
    params[27] = -0.0;
    params[5] = 0.0;
    let mut reference = params;
    assert!(advance(&model, &[], &params, &mut reference).unwrap());
    assert!(advance_in_place(&model, &[], &mut params).unwrap());
    assert_eq!(params.map(f64::to_bits), reference.map(f64::to_bits));

    params[5] = 0.0;
    assert!(!advance_in_place(&model, &[], &mut params).unwrap());
    assert_eq!(params[5].to_bits(), (-0.0_f64).to_bits());
    assert!(!advance_in_place(&model, &[], &mut params).unwrap());
}

#[test]
fn in_place_advance_checks_every_value_before_publication() {
    let model = history_model(&[(0, 24, 2), (26, 4, 20)]);
    let mut params = [1.0; 46];
    params[0] = 3.0;
    params[45] = f64::NAN;
    let before = params.map(f64::to_bits);
    assert!(advance_in_place(&model, &[], &mut params).is_err());
    assert_eq!(params.map(f64::to_bits), before);

    params[45] = 1.0;
    assert!(advance_in_place(&model, &[], &mut params[..45]).is_err());
    assert_eq!(params[24], 1.0);
}

#[test]
fn source_order_can_differ_from_disjoint_destination_order() {
    let model = two_ranges();
    let source = [2.0, 3.0, 0.0, 0.0, 4.0, 5.0];
    let mut params = [1.0; 10];
    assert!(advance(&model, &[], &source, &mut params).unwrap());
    assert_eq!(params, [1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 4.0, 5.0, 2.0, 3.0]);
    assert!(!advance(&model, &[], &source, &mut params).unwrap());
}

#[test]
fn invalid_tail_and_short_source_reject_without_partial_publication() {
    let model = two_ranges();
    for source in [&[2.0, 3.0, 0.0, 0.0, 4.0, f64::NAN][..], &[2.0, 3.0][..]] {
        let mut params = [1.0; 10];
        assert!(advance(&model, &[], source, &mut params).is_err());
        assert_eq!(params, [1.0; 10]);
    }
}

#[test]
fn entry_preflight_rejects_invalid_tail_before_copying() {
    let model = two_ranges();
    let mut params = [1.0; 10];
    assert!(seed_event_entry_pre_params(&model, &[], &[2.0, 3.0], &mut params).is_err());
    assert_eq!(params, [1.0; 10]);
}

#[test]
fn convergence_checks_typed_values_in_lane_order() {
    let model = two_ranges();
    let mut params = [-0.0, 3.0, 0.0, 0.0, 4.0, 5.0, 4.0, 5.0, 0.0, 3.0];
    assert!(event_iteration_plan_settled(&model, &[], &params).unwrap());

    params[9] = f64::NAN;
    assert!(event_iteration_plan_settled(&model, &[], &params).is_err());
    params[8] = 1.0;
    assert!(!event_iteration_plan_settled(&model, &[], &params).unwrap());
    assert!(!event_iteration_plan_settled(&model, &[], &params[..9]).unwrap());
    params[8] = 0.0;
    assert!(event_iteration_plan_settled(&model, &[], &params[..9]).is_err());
}

#[test]
fn long_real_history_compares_numeric_zeros_and_rejects_infinity() {
    let mut current = [-0.0; 32];
    let mut pre = [0.0; 32];
    assert!(finite_equal(&current, &pre));
    current[31] = f64::INFINITY;
    pre[31] = f64::INFINITY;
    assert!(!finite_equal(&current, &pre));
}
