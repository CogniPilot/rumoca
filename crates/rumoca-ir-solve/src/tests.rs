// SPEC_0021 file-size exception: this root integration fixture covers several
// cross-owner Solve contracts. split plan: move serialization and event-owner
// fixture families into dedicated test modules without duplicating builders.
mod event_iteration_partitions;
mod representative_partitions;

use super::*;
use indexmap::IndexMap;
use representative_partitions::representative_event_partition;
use rumoca_core::{SourceId, StructuredIndexBinder};

const REPRESENTATIVE_SOLVE_PROBLEM_GOLDEN: &str =
    include_str!("../tests/golden/representative_solve_problem.solve.json");

fn test_tensor_domain(count: usize) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: count as i64,
            step: 1,
        }],
    }
}

fn fixture_span() -> Span {
    Span::from_offsets(
        SourceId::from_source_name("ir_solve_tests_source_44.mo"),
        0,
        1,
    )
}

fn fixture_provenance() -> rumoca_core::ProvenanceSpan {
    fixture_span()
        .require_provenance("Solve IR fixture")
        .expect("fixture span is source-backed")
}

fn event_iteration_contract_fixture() -> SolveProblem {
    SolveProblem {
        layout: VarLayout::from_parts(IndexMap::new(), 0, 2),
        solve_layout: SolveLayout {
            variable_storage_runs: vec![SolveVariableStorageRun {
                base: scalar_slot_p(0),
                scalar_count: 1,
                role: SolveVariableStorageRole::DiscreteReal,
                value_kind: SolveVariableValueKind::Real,
            }],
            variable_declarations: vec![SolveVariableDeclaration::new(
                SolveVariableStorageRole::DiscreteReal,
                SolveVariableValueKind::Real,
            )],
            compiled_parameter_len: 2,
            discrete_real_scalar_names: vec!["z".to_string()],
            pre_param_bindings: vec![PreParamBinding {
                dest_p_index: 1,
                source: PreParamSource::P { index: 0 },
                clock_schedule: None,
            }],
            ..SolveLayout::default()
        },
        discrete: DiscreteSolveSystem {
            event_iteration_plan: EventIterationPlan::new(vec![EventIterationRun {
                variable: 0,
                pre_binding_start: 0,
                owner: EventIterationOwner::ScalarRows { start_row: 0 },
            }]),
            rhs: ScalarProgramBlock::with_source_span(
                vec![vec![
                    LinearOp::Const { dst: 0, value: 1.0 },
                    LinearOp::StoreOutput { src: 0 },
                ]],
                fixture_provenance(),
            )
            .expect("event-iteration fixture program is computable"),
            update_targets: vec![scalar_slot_p(0)],
            row_roles: vec![DiscreteRowRole::Equation],
            pre_modes: vec![DiscreteEventPreMode::FollowCurrent],
            observation_refresh: vec![false],
            integrator_history_effects: vec![IntegratorHistoryEffect::Preserve],
            clock_owners: vec![None],
            ..DiscreteSolveSystem::default()
        },
        ..SolveProblem::default()
    }
}

#[test]
fn a_problem_with_states_records_its_typed_native_refusal() {
    let mut problem = representative_solve_problem_fixture();
    assert!(
        problem
            .continuous
            .refresh_owners
            .native_assignment_refusal()
            .is_none()
    );
    issue_native_assignment_schedule(&mut problem);
    let owners = &problem.continuous.refresh_owners;
    assert!(owners.native_assignment_schedule().is_none());
    assert_eq!(
        owners.native_assignment_refusal(),
        Some(&NativeScheduleRefusal::Evaluation(
            NativeEvaluationRefusal::ContinuousStates
        ))
    );
}

/// One stateless discrete Integer row sourced from a literal classifies into
/// one typed derived output: an 8-byte Integer lane at offset 0, numbered
/// after the solver coordinates, with its literal recorded as the source.
#[test]
fn a_literal_integer_discrete_row_is_one_typed_derived_output() {
    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.variable_storage_runs[0].value_kind = SolveVariableValueKind::Integer;
    problem.solve_layout.variable_storage_runs[0].role = SolveVariableStorageRole::DiscreteValue;
    problem.solve_layout.variable_declarations[0] = SolveVariableDeclaration::new(
        SolveVariableStorageRole::DiscreteValue,
        SolveVariableValueKind::Integer,
    );
    issue_native_assignment_schedule(&mut problem);
    let owners = &problem.continuous.refresh_owners;
    let schedule = owners.native_assignment_schedule().unwrap_or_else(|| {
        panic!(
            "one literal Integer row evaluates natively: {:?}",
            owners.native_assignment_refusal()
        )
    });
    let [output] = schedule.derived_outputs() else {
        panic!("one discrete row is one derived output");
    };
    assert_eq!(
        (output.row(), output.p_index(), output.work_index()),
        (0, 0, 0)
    );
    assert_eq!(output.lane(), NativeOutputLane::Integer);
    assert_eq!(output.lane().as_str(), "i64");
    assert_eq!(output.lane_offset(), 0);
    assert_eq!(
        output.integer_source(),
        Some(NativeIntegerSource::Literal(1))
    );
    assert_eq!(schedule.lane_bytes(), 8);
}

#[test]
fn an_integer_external_input_is_one_typed_input_lane() {
    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.variable_storage_runs[0].value_kind = SolveVariableValueKind::Integer;
    problem.solve_layout.variable_storage_runs[0].role = SolveVariableStorageRole::DiscreteValue;
    problem.solve_layout.variable_declarations[0] = SolveVariableDeclaration::new(
        SolveVariableStorageRole::DiscreteValue,
        SolveVariableValueKind::Integer,
    );
    problem
        .solve_layout
        .variable_storage_runs
        .push(SolveVariableStorageRun {
            base: scalar_slot_p(2),
            scalar_count: 1,
            role: SolveVariableStorageRole::ExternalInput,
            value_kind: SolveVariableValueKind::Integer,
        });
    problem
        .solve_layout
        .variable_declarations
        .push(SolveVariableDeclaration::new(
            SolveVariableStorageRole::ExternalInput,
            SolveVariableValueKind::Integer,
        ));
    problem.solve_layout.compiled_parameter_len = 3;
    problem.layout = VarLayout::from_parts(IndexMap::new(), 0, 3);
    issue_native_assignment_schedule(&mut problem);
    let owners = &problem.continuous.refresh_owners;
    let schedule = owners.native_assignment_schedule().unwrap_or_else(|| {
        panic!(
            "an Integer input beside a literal row evaluates natively: {:?}",
            owners.native_assignment_refusal()
        )
    });
    assert_eq!(schedule.input_runs().len(), 1);
    let lane = schedule
        .input_lane(2)
        .expect("the issued input run owns P[2]");
    assert_eq!(lane.p_index(), 2);
    assert_eq!(lane.lane(), NativeOutputLane::Integer);
    assert_eq!(lane.lane_offset(), 0);
    assert_eq!(schedule.input_lane_bytes(), 8);
}

#[test]
fn event_iteration_contract_accepts_complete_typed_reverse_bijection() {
    event_iteration_contract_fixture()
        .validate_shape_contract()
        .expect("complete typed producer, plan, and pre binding must validate");
}

#[test]
fn event_iteration_contract_rejects_a_pre_lane_that_aliases_a_current_lane() {
    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.pre_param_bindings[0].dest_p_index = 0;

    let error = problem
        .validate_shape_contract()
        .expect_err("a previous-value lane cannot share storage with a current lane");
    assert!(
        error.to_string().contains("current and pre lanes overlap"),
        "{error}"
    );
}

#[test]
fn event_iteration_contract_rejects_scalar_owner_relabelled_to_hold() {
    let mut problem = event_iteration_contract_fixture();
    problem.discrete.event_iteration_plan.runs[0].owner = EventIterationOwner::Hold;

    let error = problem
        .validate_shape_contract()
        .expect_err("a live scalar producer cannot be hidden by relabelling its owner Hold");
    assert!(error.to_string().contains("equation producer"), "{error}");
}

#[test]
fn event_iteration_contract_rejects_coordinated_storage_relabel_and_plan_deletion() {
    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.variable_storage_runs[0].role = SolveVariableStorageRole::Parameter;
    problem.discrete.event_iteration_plan.runs.clear();
    problem.solve_layout.pre_param_bindings.clear();
    problem.discrete.row_roles[0] = DiscreteRowRole::EventAction;

    let error = problem.validate_shape_contract().expect_err(
        "an equation producer cannot escape reverse ownership by relabelling its storage role",
    );
    assert!(
        error.to_string().contains("immutable declaration"),
        "{error}"
    );
}

#[test]
fn variable_declaration_replay_rejects_boolean_to_integer_relabel() {
    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.variable_storage_runs[0].role = SolveVariableStorageRole::DiscreteValue;
    problem.solve_layout.variable_storage_runs[0].value_kind = SolveVariableValueKind::Integer;

    let error = problem
        .validate_shape_contract()
        .expect_err("storage metadata cannot relabel the canonical declared value kind");
    assert!(
        error.to_string().contains("immutable declaration"),
        "{error}"
    );
}

#[test]
fn variable_declaration_constructs_only_role_compatible_time_domains() {
    assert_eq!(
        SolveVariableDeclaration::new(
            SolveVariableStorageRole::Parameter,
            SolveVariableValueKind::Real,
        )
        .time_domain(),
        SolveVariableTimeDomain::Static
    );
    assert_eq!(
        SolveVariableDeclaration::new(
            SolveVariableStorageRole::DiscreteReal,
            SolveVariableValueKind::Real,
        )
        .time_domain(),
        SolveVariableTimeDomain::EventDiscrete
    );
    assert_eq!(
        SolveVariableDeclaration::event_discontinuous(
            SolveVariableStorageRole::Output,
            SolveVariableValueKind::Real,
        )
        .expect("a proved Real output may be event-held")
        .time_domain(),
        SolveVariableTimeDomain::EventDiscontinuous
    );
    assert!(
        SolveVariableDeclaration::event_discontinuous(
            SolveVariableStorageRole::State,
            SolveVariableValueKind::Real,
        )
        .is_err(),
        "state storage cannot forge an event-discontinuous declaration"
    );
}

#[test]
fn host_inputs_require_scalar_integer_parameters_with_no_writer() {
    use rumoca_core::initialization_input::InitializationInput;
    let input = SolveVariableDeclaration::from_initialization_input(InitializationInput::ProcessId);
    let mut wire = serde_json::to_value(input).unwrap();
    assert_eq!(
        serde_json::from_value::<SolveVariableDeclaration>(wire.clone()).unwrap(),
        input
    );
    wire["value_kind"] = serde_json::json!("Real");
    assert!(serde_json::from_value::<SolveVariableDeclaration>(wire).is_err());

    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.parameter_count = 1;
    problem.solve_layout.variable_declarations[0] = input;
    let storage = &mut problem.solve_layout.variable_storage_runs[0];
    storage.role = SolveVariableStorageRole::Parameter;
    storage.value_kind = SolveVariableValueKind::Integer;
    let error = super::validate_variable_storage_runs(&problem).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("host input has an equation writer"),
        "{error}"
    );
    problem.solve_layout.variable_storage_runs[0].scalar_count = 2;
    let error = super::validate_variable_storage_runs(&problem).unwrap_err();
    assert!(error.to_string().contains("one parameter slot"), "{error}");
}

#[test]
fn variable_declaration_wire_rejects_forged_time_domain() {
    let problem = event_iteration_contract_fixture();
    let mut wire = serde_json::to_value(problem).expect("fixture Solve problem serializes");
    wire["solve_layout"]["variable_declarations"][0]["time_domain"] =
        serde_json::json!("continuous_time");
    let error = serde_json::from_value::<SolveProblem>(wire)
        .expect_err("wire replay must reject a domain incompatible with discrete storage");
    assert!(
        error.to_string().contains("requires time domain"),
        "{error}"
    );
}

#[test]
fn event_iteration_contract_rejects_deleted_run_and_pre_binding() {
    let mut problem = event_iteration_contract_fixture();
    problem.discrete.event_iteration_plan.runs.clear();
    problem.solve_layout.pre_param_bindings.clear();

    let error = problem
        .validate_shape_contract()
        .expect_err("canonical discrete storage requires both its plan run and pre binding");
    assert!(error.to_string().contains("reverse bijection"), "{error}");
}

#[test]
fn event_iteration_contract_rejects_short_clock_column_without_panicking() {
    let mut problem = event_iteration_contract_fixture();
    problem.discrete.clock_owners.clear();

    let error = problem
        .validate_shape_contract()
        .expect_err("a truncated clock column must reject through the checked validator");
    assert!(error.to_string().contains("clock range"), "{error}");
}

#[test]
fn variable_storage_contract_rejects_external_input_producer() {
    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.variable_storage_runs[0].role = SolveVariableStorageRole::ExternalInput;
    problem.solve_layout.variable_declarations[0] = SolveVariableDeclaration::new(
        SolveVariableStorageRole::ExternalInput,
        SolveVariableValueKind::Real,
    );
    problem.discrete.event_iteration_plan.runs.clear();
    problem.solve_layout.pre_param_bindings.clear();
    problem.discrete.row_roles[0] = DiscreteRowRole::EventAction;

    let error = problem
        .validate_shape_contract()
        .expect_err("an external input is read-only even for an event-action producer");
    assert!(
        error
            .to_string()
            .contains("canonical non-discrete variable"),
        "{error}"
    );
}

#[test]
fn variable_storage_contract_rejects_forged_discrete_value_kind() {
    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.variable_storage_runs[0].role = SolveVariableStorageRole::DiscreteValue;
    problem.solve_layout.variable_storage_runs[0].value_kind = SolveVariableValueKind::String;

    let error = problem
        .validate_shape_contract()
        .expect_err("a wire cannot relabel a discrete runtime coordinate as String");
    assert!(
        error.to_string().contains("immutable declaration"),
        "{error}"
    );
}

#[test]
fn tensor_output_count_uses_compact_domain_bounds() {
    let domain = test_tensor_domain(1_000_000);
    let output_map = TensorOutputMap::dense_contiguous(7, &domain)
        .expect("large domain has valid dense strides");

    assert_eq!(
        output_map.output_count(&domain),
        Ok(1_000_007),
        "output count should be derived from compact bounds"
    );
}

#[test]
fn tensor_output_count_combines_correlated_terms_per_dimension() {
    let domain = test_tensor_domain(4);
    let output_map = TensorOutputMap {
        start: 3,
        strides: vec![
            AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: -2,
            },
            AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 3,
            },
        ],
    };

    assert_eq!(output_map.output_count(&domain), Ok(7));
}

#[test]
fn tensor_output_indices_combine_terms_before_checked_arithmetic() {
    let domain = test_tensor_domain(3);
    let output_map = TensorOutputMap {
        start: 3,
        strides: vec![
            AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: isize::MAX,
            },
            AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 1,
            },
            AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: -isize::MAX,
            },
        ],
    };

    assert_eq!(output_map.output_indices(&domain), Ok(vec![3, 4, 5]));
}

#[test]
fn tensor_shape_contract_validates_large_domain_without_scalarizing_it() {
    let domain = test_tensor_domain(1_000_000_000);
    let block = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            output_map: TensorOutputMap::dense_contiguous(0, &domain)
                .expect("large domain has valid dense strides"),
            domain,
            base_ops: vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            load_strides: Vec::new(),
            const_strides: Vec::new(),
            metadata: TensorNodeMetadata::default(),
            span: fixture_span(),
        }],
    };

    block
        .validate_shape_contract("large compact tensor")
        .expect("compact tensor validation must not materialize domain points");
}

#[test]
fn tensor_shape_contract_accepts_empty_map_and_affine_stencil_domains() {
    let domain = test_tensor_domain(0);
    let output_map = TensorOutputMap::dense_contiguous(17, &domain)
        .expect("empty domain has valid dense strides");
    let node = |affine_stencil| {
        let base_ops = vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::StoreOutput { src: 0 },
        ];
        if affine_stencil {
            ComputeNode::AffineStencil {
                domain: domain.clone(),
                output_map: output_map.clone(),
                base_ops,
                load_strides: Vec::new(),
                const_strides: Vec::new(),
                metadata: TensorNodeMetadata::default(),
                span: fixture_span(),
            }
        } else {
            ComputeNode::Map {
                domain: domain.clone(),
                output_map: output_map.clone(),
                base_ops,
                load_strides: Vec::new(),
                const_strides: Vec::new(),
                metadata: TensorNodeMetadata::default(),
                span: fixture_span(),
            }
        }
    };

    for tensor_node in [node(false), node(true)] {
        let block = ComputeBlock {
            nodes: vec![tensor_node],
        };
        block
            .validate_shape_contract("empty compact tensor")
            .expect("empty Map and AffineStencil domains are valid zero-iteration tensors");
        assert_eq!(block.len(), Ok(0));
        assert!(block.is_empty());
    }
}

#[test]
fn tensor_shape_contract_combines_duplicate_load_strides_before_range_validation() {
    let domain = test_tensor_domain(3);
    let block = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            output_map: TensorOutputMap::dense_contiguous(0, &domain)
                .expect("three-element domain has valid dense strides"),
            domain,
            base_ops: vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            load_strides: vec![
                AffineStencilLoadStride {
                    op_position: 0,
                    terms: vec![AffineStencilIndexStrideTerm {
                        dimension: 0,
                        stride: isize::MAX,
                    }],
                },
                AffineStencilLoadStride {
                    op_position: 0,
                    terms: vec![AffineStencilIndexStrideTerm {
                        dimension: 0,
                        stride: 1,
                    }],
                },
                AffineStencilLoadStride {
                    op_position: 0,
                    terms: vec![AffineStencilIndexStrideTerm {
                        dimension: 0,
                        stride: -isize::MAX,
                    }],
                },
            ],
            const_strides: Vec::new(),
            metadata: TensorNodeMetadata::default(),
            span: fixture_span(),
        }],
    };

    block
        .validate_shape_contract("correlated load strides")
        .expect("the combined load stride is one");
}

#[test]
fn tensor_shape_contract_rejects_stride_metadata_at_the_ir_boundary() {
    let domain = test_tensor_domain(2);
    let block = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            output_map: TensorOutputMap::dense_contiguous(0, &domain)
                .expect("two-element domain has valid dense strides"),
            domain,
            base_ops: vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            load_strides: vec![AffineStencilLoadStride {
                op_position: 0,
                terms: vec![AffineStencilIndexStrideTerm {
                    dimension: 0,
                    stride: 1,
                }],
            }],
            const_strides: Vec::new(),
            metadata: TensorNodeMetadata::default(),
            span: fixture_span(),
        }],
    };

    let error = block
        .validate_shape_contract("invalid load stride")
        .expect_err("a load stride on Const must fail in Solve IR");
    assert!(
        matches!(
            error,
            SolveProblemShapeContractError::AffineStrideOperation {
                actual: Some("Const"),
                ..
            }
        ),
        "{error}"
    );
}

#[test]
fn tensor_shape_contract_rejects_non_finite_combined_constant_stride() {
    let domain = test_tensor_domain(2);
    let block = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            output_map: TensorOutputMap::dense_contiguous(0, &domain)
                .expect("two-element domain has valid dense strides"),
            domain,
            base_ops: vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            load_strides: Vec::new(),
            const_strides: vec![
                AffineStencilConstStride {
                    op_position: 0,
                    terms: vec![AffineStencilConstStrideTerm {
                        dimension: 0,
                        stride: f64::MAX,
                    }],
                },
                AffineStencilConstStride {
                    op_position: 0,
                    terms: vec![AffineStencilConstStrideTerm {
                        dimension: 0,
                        stride: f64::MAX,
                    }],
                },
            ],
            metadata: TensorNodeMetadata::default(),
            span: fixture_span(),
        }],
    };

    assert!(matches!(
        block.validate_shape_contract("constant stride overflow"),
        Err(
            SolveProblemShapeContractError::NonFiniteAffineConstantStride {
                op_position: 0,
                stride_dimension: 0,
                ..
            }
        )
    ));
}

#[test]
fn scalar_program_block_with_source_span_preserves_explicit_fixture_span() {
    let block = ScalarProgramBlock::with_source_span(
        vec![vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::StoreOutput { src: 0 },
        ]],
        fixture_provenance(),
    )
    .expect("scalar fixture is computable");
    assert_eq!(block.program_spans(), [fixture_span()]);
}

fn make_layout(y_shapes: &[(&str, Vec<usize>)], p_shapes: &[(&str, Vec<usize>)]) -> VarLayout {
    make_layout_with_private_parameters(y_shapes, p_shapes, 0)
}

fn make_layout_with_private_parameters(
    y_shapes: &[(&str, Vec<usize>)],
    p_shapes: &[(&str, Vec<usize>)],
    private_parameters: usize,
) -> VarLayout {
    let mut bindings = IndexMap::new();
    let mut shapes = IndexMap::new();
    let mut y_offset = 0usize;
    let mut p_offset = 0usize;
    for (name, shape) in y_shapes {
        let size: usize = shape.iter().product();
        bindings.insert(name.to_string(), scalar_slot_y(y_offset));
        shapes.insert(name.to_string(), shape.clone());
        y_offset += size;
    }
    for (name, shape) in p_shapes {
        let size: usize = shape.iter().product();
        bindings.insert(name.to_string(), scalar_slot_p(p_offset));
        shapes.insert(name.to_string(), shape.clone());
        p_offset += size;
    }
    let shape_spans = shapes
        .keys()
        .map(|name| (name.clone(), fixture_span()))
        .collect();
    VarLayout::from_parts_with_shapes_and_spans(
        bindings,
        shapes,
        shape_spans,
        y_offset,
        p_offset + private_parameters,
    )
    .expect("representative Solve fixture layout should satisfy shape contract")
}

fn representative_solve_problem_fixture() -> SolveProblem {
    SolveProblem {
        schema_version: SOLVE_SCHEMA_VERSION,
        cartesian_pairs: None,
        mechanical_step: None,
        layout: make_layout_with_private_parameters(
            &[("x", vec![1]), ("y", vec![1]), ("hold.y", vec![1])],
            &[("p", vec![1]), ("__pre__.hold.y", vec![1])],
            3,
        ),
        solve_layout: representative_solve_layout(),
        continuous: representative_continuous_system(),
        initialization: representative_initialization_system(),
        discrete: representative_discrete_system(),
        events: representative_event_partition(),
        clocks: representative_clock_partition(),
        row_arithmetic: SolveArithmeticProfile::BINARY64,
    }
}

fn representative_solve_layout() -> SolveLayout {
    SolveLayout {
        state_scalar_count: 1,
        algebraic_scalar_count: 1,
        output_scalar_count: 1,
        parameter_count: 1,
        compiled_parameter_len: 5,
        discrete_real_scalar_names: vec!["hold.y".to_string()],
        relation_memory_parameter_indices: vec![2],
        initial_event_parameter_index: Some(3),
        pre_param_bindings: vec![PreParamBinding {
            dest_p_index: 1,
            source: PreParamSource::Y { index: 2 },
            clock_schedule: None,
        }],
        ..SolveLayout::default()
    }
}

fn representative_continuous_system() -> ContinuousSolveSystem {
    ContinuousSolveSystem {
        implicit_rhs: ComputeBlock {
            nodes: vec![ComputeNode::ScalarPrograms(
                ScalarProgramBlock::with_source_span(
                    vec![vec![
                        LinearOp::LoadY { dst: 0, index: 0 },
                        LinearOp::LoadP { dst: 1, index: 0 },
                        LinearOp::Binary {
                            dst: 2,
                            op: BinaryOp::Sub,
                            lhs: 0,
                            rhs: 1,
                        },
                        LinearOp::StoreOutput { src: 2 },
                    ]],
                    fixture_provenance(),
                )
                .expect("implicit scalar fixture is computable"),
            )],
        },
        implicit_row_targets: (vec![Some(scalar_slot_y(1))]).into(),
        algebraic_projection_plan: AlgebraicProjectionPlan {
            blocks: (vec![AlgebraicProjectionBlock {
                rows: vec![0],
                y_indices: vec![1],
                tearing: None,
                alternate_charts: Vec::new(),
            }])
            .into(),
        },
        residual: ComputeBlock::from_scalar_program_block(
            ScalarProgramBlock::with_source_span(
                vec![vec![
                    LinearOp::LoadY { dst: 0, index: 1 },
                    LinearOp::StoreOutput { src: 0 },
                ]],
                fixture_provenance(),
            )
            .expect("residual scalar fixture is computable"),
        ),
        manifold_residual: ComputeBlock::default(),
        manifold_projection_plan: AlgebraicProjectionPlan::default(),
        derivative_rhs: representative_derivative_rhs(),
        refresh_owners: ContinuousRefreshOwners::default(),
        reduced_chart_set: ReducedChartSet::default(),
        unlocalizable_guards: Vec::new(),
    }
}

fn representative_derivative_rhs() -> ComputeBlock {
    ComputeBlock {
        nodes: vec![ComputeNode::MatMul {
            lhs_ops: vec![LinearOp::LoadP { dst: 0, index: 0 }],
            lhs_start: 0,
            rhs_ops: vec![LinearOp::LoadY { dst: 1, index: 0 }],
            rhs_start: 1,
            m: 1,
            k: 1,
            n: 1,
            lhs_pattern: crate::fixture_pattern(1, 1, true),
            rhs_pattern: crate::fixture_pattern(1, 1, false),
            metadata: TensorNodeMetadata::default(),
            span: Span::DUMMY,
        }],
    }
}

fn representative_initialization_system() -> InitializationSolveSystem {
    InitializationSolveSystem::construct(crate::InitializationSystemInput {
        row_roles: vec![InitializationRowRole::SurplusCheck],
        residual: ComputeBlock::from_scalar_program_block(
            ScalarProgramBlock::with_source_span(
                vec![vec![
                    LinearOp::Const { dst: 0, value: 0.0 },
                    LinearOp::StoreOutput { src: 0 },
                ]],
                fixture_provenance(),
            )
            .expect("initial scalar fixture is computable"),
        ),
        projection_plan: InitializationProjectionPlan::default(),
        update_rhs: ScalarProgramBlock::default(),
        update_targets: Vec::new(),
        manifold_row_count: 0,
        given_state_indices: crate::index_runs::IndexRuns::default(),
    })
    .expect("initialization fixture has one checked owner per coordinate")
}

fn representative_discrete_system() -> DiscreteSolveSystem {
    DiscreteSolveSystem {
        event_iteration_plan: EventIterationPlan::default(),
        runtime_assignment_rhs: ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadP { dst: 0, index: 2 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_provenance(),
        )
        .expect("runtime assignment fixture is computable"),
        runtime_assignment_targets: vec![scalar_slot_p(2)],
        runtime_assignment_roles: vec![RuntimeAssignmentRole::RelationEvaluating],
        post_commit_assignment_rhs: ScalarProgramBlock::default(),
        post_commit_assignment_targets: Vec::new(),
        post_commit_assignment_runtime_rows: Vec::new(),
        rhs: ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadY { dst: 0, index: 1 },
                LinearOp::Const { dst: 1, value: 0.0 },
                LinearOp::Compare {
                    dst: 2,
                    op: CompareOp::Gt,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ]],
            fixture_provenance(),
        )
        .expect("discrete scalar fixture is computable"),
        update_targets: vec![scalar_slot_y(2)],
        row_roles: vec![DiscreteRowRole::EventAction],
        pre_modes: vec![DiscreteEventPreMode::Fixed],
        observation_refresh: vec![false],
        observation_refresh_reads_y: false,
        integrator_history_effects: vec![IntegratorHistoryEffect::Restart],
        clock_owners: vec![None],
        guarded_assignments: Vec::new(),
        event_transactions: Vec::new(),
        structured_rhs: ComputeBlock::default(),
        structured_updates: Vec::new(),
        clock_partition_order: Vec::new(),
        clock_partition_intermediates: ScalarProgramBlock::default(),
        clock_partition_intermediate_targets: Vec::new(),
        clock_partition_intermediate_clocks: Vec::new(),
    }
}

fn structured_discrete_fixture(base: ScalarSlot) -> (ComputeBlock, StructuredDiscreteUpdate) {
    let domain = test_tensor_domain(2);
    let node = ComputeNode::Map {
        output_map: TensorOutputMap::dense_contiguous(0, &domain).unwrap(),
        domain: domain.clone(),
        base_ops: vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::StoreOutput { src: 0 },
        ],
        load_strides: Vec::new(),
        const_strides: Vec::new(),
        metadata: TensorNodeMetadata::default(),
        span: fixture_span(),
    };
    let update = StructuredDiscreteUpdate {
        node_index: 0,
        target: StructuredDiscreteTargetMap {
            base,
            map: TensorOutputMap::dense_contiguous(0, &domain).unwrap(),
        },
        role: DiscreteRowRole::EventAction,
        pre_mode: DiscreteEventPreMode::FollowCurrent,
        observation_refresh: false,
        integrator_history_effect: IntegratorHistoryEffect::Preserve,
        clock_owner: None,
    };
    (ComputeBlock { nodes: vec![node] }, update)
}

fn guarded_range_program(output_count: usize) -> Vec<LinearOp> {
    let mut program = (0..output_count)
        .map(|index| LinearOp::Const {
            dst: index as Reg,
            value: index as f64,
        })
        .collect::<Vec<_>>();
    program.push(LinearOp::StoreOutputRange {
        start: 0,
        count: output_count,
        stride: 1,
    });
    program
}

#[test]
fn guarded_assignment_program_owns_compact_target_ranges() {
    let program = GuardedAssignmentProgram::checked(
        guarded_range_program(3),
        fixture_provenance(),
        [(scalar_slot_p(2), 3)],
        DiscreteRowRole::Equation,
        DiscreteEventPreMode::Fixed,
        false,
        IntegratorHistoryEffect::Restart,
        Vec::new(),
    )
    .expect("one compact guarded range is valid");

    assert_eq!(program.output_count(), 3);
    assert_eq!(program.register_count(), 3);
    assert_eq!(program.target_ranges().len(), 1);
    assert_eq!(program.target_ranges()[0].base(), scalar_slot_p(2));
    assert_eq!(program.target_ranges()[0].count(), 3);
}

#[test]
fn guarded_assignment_program_rejects_overlapping_target_ranges() {
    let error = GuardedAssignmentProgram::checked(
        guarded_range_program(4),
        fixture_provenance(),
        [(scalar_slot_p(0), 2), (scalar_slot_p(1), 2)],
        DiscreteRowRole::Equation,
        DiscreteEventPreMode::Fixed,
        false,
        IntegratorHistoryEffect::Restart,
        Vec::new(),
    )
    .expect_err("overlapping target ranges cannot be constructed");

    assert!(matches!(
        error,
        SolveProblemShapeContractError::GuardedAssignmentProgram {
            detail: "target ranges overlap",
            ..
        }
    ));
}

#[test]
fn guarded_assignment_wire_replays_output_width_proof() {
    let program = GuardedAssignmentProgram::checked(
        guarded_range_program(2),
        fixture_provenance(),
        [(scalar_slot_p(0), 2)],
        DiscreteRowRole::EventAction,
        DiscreteEventPreMode::FollowCurrent,
        false,
        IntegratorHistoryEffect::Preserve,
        Vec::new(),
    )
    .expect("guarded fixture is valid");
    let mut wire = serde_json::to_value(program).expect("serialize guarded fixture");
    wire["target_ranges"][0]["count"] = serde_json::json!(3);

    let error = serde_json::from_value::<GuardedAssignmentProgram>(wire)
        .expect_err("wire cannot forge target/output coverage");
    assert!(
        error
            .to_string()
            .contains("program output width does not equal its compact target ranges")
    );
}

#[test]
fn solve_variable_declaration_wire_replays_time_domain_proof() {
    let forged = serde_json::json!({
        "role": "State",
        "value_kind": "Real",
        "time_domain": "event_discontinuous"
    });
    let error = serde_json::from_value::<SolveVariableDeclaration>(forged)
        .expect_err("wire replay cannot forge an event-discontinuous state");
    assert!(
        error
            .to_string()
            .contains("State Real storage cannot be event-discontinuous")
    );

    let valid = SolveVariableDeclaration::event_discontinuous(
        SolveVariableStorageRole::Output,
        SolveVariableValueKind::Real,
    )
    .expect("real output admits the proved domain");
    let replayed = serde_json::from_value::<SolveVariableDeclaration>(
        serde_json::to_value(valid).expect("serialize declaration"),
    )
    .expect("valid declaration replays through its constructor");
    assert_eq!(replayed, valid);
}

fn event_transaction_fixture_with_table() -> (EventTransactionProgram, SolvePureCallTable) {
    let arithmetic = SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
    );
    let tensor = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![2]).unwrap();
    let mut table = SolvePureCallTable::builder(arithmetic);
    let owner = table
        .add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![tensor.clone()],
            vec![
                SolvePureCallOutput::result(tensor.clone()),
                SolvePureCallOutput::assertion_predicate(),
            ],
            fixture_span(),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], fixture_span())?;
                builder.store(outputs[0], value, fixture_span())?;
                let predicate = builder.constant(SolveValue::boolean(true), fixture_span())?;
                builder.store(outputs[1], predicate, fixture_span())
            },
        )
        .unwrap();
    let transaction = EventTransactionProgram::checked(
        EventTransactionConstruction {
            site: table.call_site(owner).unwrap(),
            inputs: vec![(scalar_slot_p(2), tensor.clone())],
            targets: vec![(scalar_slot_p(0), tensor, None)],
            producer_owners: vec![EventTransactionProducerOwner::ScalarRows { start_row: 0 }],
            assertions: vec![SolveEventAction {
                kind: SolveEventActionKind::Assert,
                message: SolveEventMessage {
                    parts: vec![SolveEventMessagePart::Text("checked".to_string())],
                },
                span: fixture_span(),
                origin: "source".to_string(),
                clock_owner: None,
                assertion_projection: None,
            }],
            assertion_action_indices: vec![vec![0]],
            statement_count: 2,
            clock_owners: Vec::new(),
        },
        fixture_provenance(),
    )
    .expect("one aggregate input and atomic target form a transaction");
    (transaction, table.finish())
}

fn event_transaction_fixture() -> EventTransactionProgram {
    event_transaction_fixture_with_table().0
}

#[test]
fn event_transaction_owns_compact_typed_storage_ranges() {
    let transaction = event_transaction_fixture();
    assert_eq!(transaction.inputs().len(), 1);
    assert_eq!(transaction.inputs()[0].source(), scalar_slot_p(2));
    assert_eq!(transaction.inputs()[0].value_type().scalar_count(), 2);
    assert_eq!(transaction.targets().len(), 1);
    assert_eq!(transaction.targets()[0].base(), scalar_slot_p(0));
    assert_eq!(transaction.statement_count(), 2);
    assert_eq!(transaction.assertion_count(), 1);
}

#[test]
fn event_transaction_wire_rejects_a_forged_target_type() {
    let (transaction, table) = event_transaction_fixture_with_table();
    let _scope = table.enter_wire_scope();
    let mut wire = serde_json::to_value(transaction).unwrap();
    wire["targets"][0]["value_type"]["dimensions"] = serde_json::json!([3]);
    wire["targets"][0]["value_type"]["scalar_count"] = serde_json::json!(3);
    let error = serde_json::from_value::<EventTransactionProgram>(wire).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("typed call outputs do not match atomic targets"),
        "wire replay derives the target interface from its issued site: {error}"
    );
}

#[test]
fn event_transaction_wire_rejects_interface_claims_on_its_site() {
    let (transaction, table) = event_transaction_fixture_with_table();
    let _scope = table.enter_wire_scope();
    let mut wire = serde_json::to_value(transaction).unwrap();
    wire["site"]["outputs"] = serde_json::json!([]);
    let error = serde_json::from_value::<EventTransactionProgram>(wire).unwrap_err();
    assert!(
        error.to_string().contains("unknown field `outputs`"),
        "a site is its owner id and nothing else: {error}"
    );
}

#[test]
fn event_transaction_wire_requires_complete_producer_and_action_projections() {
    let (transaction, table) = event_transaction_fixture_with_table();
    let _scope = table.enter_wire_scope();
    let mut missing_owner = serde_json::to_value(&transaction).unwrap();
    missing_owner["producer_owners"] = serde_json::json!([]);
    let owner_error = serde_json::from_value::<EventTransactionProgram>(missing_owner).unwrap_err();
    assert!(
        owner_error
            .to_string()
            .contains("producer projections do not cover the complete target tuple")
    );

    let mut missing_action = serde_json::to_value(&transaction).unwrap();
    missing_action["assertion_action_indices"][0] = serde_json::json!([]);
    let action_error =
        serde_json::from_value::<EventTransactionProgram>(missing_action).unwrap_err();
    assert!(
        action_error
            .to_string()
            .contains("one assertion predicate has no event-action projection")
    );
}

#[test]
fn solve_model_wire_rejects_a_forged_event_transaction_call_owner() {
    let (transaction, pure_calls) = event_transaction_fixture_with_table();
    let solve_layout = SolveLayout {
        variable_storage_runs: vec![SolveVariableStorageRun {
            base: scalar_slot_p(0),
            scalar_count: 2,
            role: SolveVariableStorageRole::DiscreteReal,
            value_kind: SolveVariableValueKind::Real,
        }],
        variable_declarations: vec![SolveVariableDeclaration::new(
            SolveVariableStorageRole::DiscreteReal,
            SolveVariableValueKind::Real,
        )],
        compiled_parameter_len: 6,
        discrete_real_scalar_names: vec!["x[1]".into(), "x[2]".into()],
        pre_param_bindings: vec![
            PreParamBinding {
                dest_p_index: 4,
                source: PreParamSource::P { index: 0 },
                clock_schedule: None,
            },
            PreParamBinding {
                dest_p_index: 5,
                source: PreParamSource::P { index: 1 },
                clock_schedule: None,
            },
        ],
        ..SolveLayout::default()
    };
    let discrete = DiscreteSolveSystem {
        rhs: ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 0.0 },
                LinearOp::StoreOutput { src: 0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_provenance(),
        )
        .unwrap(),
        update_targets: vec![scalar_slot_p(0), scalar_slot_p(1)],
        row_roles: vec![DiscreteRowRole::Equation; 2],
        pre_modes: vec![DiscreteEventPreMode::FollowCurrent; 2],
        observation_refresh: vec![false; 2],
        integrator_history_effects: vec![IntegratorHistoryEffect::Preserve; 2],
        clock_owners: vec![None; 2],
        event_iteration_plan: EventIterationPlan::new(vec![EventIterationRun {
            variable: 0,
            pre_binding_start: 0,
            owner: EventIterationOwner::EventTransaction {
                program_index: 0,
                target_index: 0,
            },
        }]),
        event_transactions: vec![transaction.clone()],
        ..DiscreteSolveSystem::default()
    };
    let events = SolveEventPartition {
        actions: transaction.assertions().to_vec(),
        action_conditions: ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 0.0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_provenance(),
        )
        .unwrap(),
        ..SolveEventPartition::default()
    };
    let model = SolveModel {
        problem: SolveProblem {
            layout: VarLayout::from_parts(IndexMap::new(), 0, 6),
            solve_layout,
            discrete,
            events,
            ..SolveProblem::default()
        },
        pure_calls,
        ..SolveModel::default()
    };
    model
        .validate()
        .expect("fixture has one exact issued owner");

    let _scope = model.pure_calls.enter_wire_scope();
    let mut wire = serde_json::to_value(&model.problem).unwrap();
    wire["discrete"]["event_transactions"][0]["site"]["owner"] = serde_json::json!(1);
    let error = serde_json::from_value::<SolveProblem>(wire).unwrap_err();
    assert!(
        error.to_string().contains("unknown owner 1"),
        "wire replay must resolve the exact model-level owner link: {error}"
    );
}

fn representative_clock_partition() -> SolveClockPartition {
    SolveClockPartition {
        periodic_event_schedules: vec![
            PeriodicEventSchedule::new(rumoca_core::ClockLattice::from_seconds(0.1, 0.0).unwrap())
                .unwrap(),
        ],
        activation_parameter_indices: vec![4],
    }
}

#[test]
fn solve_model_resolves_start_relative_schedules_at_instance_boundary() {
    let lattice = rumoca_core::ClockLattice::from_seconds(0.25, 0.25).unwrap();
    let schedule = rumoca_core::PeriodicClockSchedule::simulation_start_relative(lattice).unwrap();
    let mut model = SolveModel::default();
    model.problem.clocks.periodic_event_schedules =
        vec![PeriodicEventSchedule::from_schedule(schedule).unwrap()];

    let resolved = model.resolved_periodic_schedules_at(2.0).unwrap();
    let schedule = &resolved.problem.clocks.periodic_event_schedules[0];
    assert_eq!(schedule.anchor(), rumoca_core::ClockPhaseAnchor::Absolute);
    assert_eq!(schedule.phase_seconds(), 2.25);
    assert_eq!(
        model.problem.clocks.periodic_event_schedules[0].anchor(),
        rumoca_core::ClockPhaseAnchor::SimulationStart,
        "compile-time Solve IR must remain independent of instance startTime"
    );
}

#[test]
fn solve_model_without_periodic_schedules_is_borrowed_not_copied() {
    let model = SolveModel::default();
    let resolved = model.resolved_periodic_schedules_at(2.0).unwrap();
    assert!(
        matches!(resolved, std::borrow::Cow::Borrowed(borrowed) if std::ptr::eq(borrowed, &model)),
        "a model with nothing to resolve must not be cloned at instantiation"
    );
}

fn assert_same_json_shape<T: serde::Serialize>(actual: &T, expected: &T) {
    assert_eq!(
        serde_json::to_value(actual).expect("serialize actual"),
        serde_json::to_value(expected).expect("serialize expected")
    );
}

#[test]
fn y_slice_returns_some_for_y_array_variable() {
    let layout = make_layout(&[("x", vec![3, 3])], &[]);
    let src = layout
        .y_slice("x")
        .expect("3×3 Y-slot variable should yield YSlice");
    assert!(matches!(src, TensorSource::YSlice { start: 0, shape } if shape == [3, 3]));
}

#[test]
fn p_slice_returns_some_for_p_array_variable() {
    let layout = make_layout(&[], &[("A", vec![2, 4])]);
    let src = layout
        .p_slice("A")
        .expect("2×4 P-slot variable should yield PSlice");
    assert!(matches!(src, TensorSource::PSlice { start: 0, shape } if shape == [2, 4]));
}

#[test]
fn indexed_bindings_are_derived_from_shape_metadata() {
    let layout = make_layout(&[("body.frame.R.T", vec![3, 3])], &[]);
    let entries = layout
        .indexed_slots("body.frame.R.T")
        .expect("array layout should expose structured scalar slots");

    assert_eq!(entries.len(), 9);
    assert_eq!(entries[0].indices, vec![1, 1]);
    assert!(matches!(entries[0].slot, ScalarSlot::Y { index: 0, .. }));
    assert_eq!(entries[8].indices, vec![3, 3]);
    assert!(matches!(entries[8].slot, ScalarSlot::Y { index: 8, .. }));
}

#[test]
fn scalar_program_block_rejects_span_count_mismatch_with_span() {
    let span = Span::from_offsets(SourceId::from_source_name("bad_scalar_spans.mo"), 2, 5);

    let err = ScalarProgramBlock::with_program_spans(
        vec![vec![LinearOp::StoreOutput { src: 0 }]],
        vec![span, span],
    )
    .expect_err("explicit scalar row spans must match row count");

    assert!(matches!(
        err,
        SolveProblemShapeContractError::ScalarProgramSpanMismatch {
            programs: 1,
            spans: 2,
            span: actual,
            ..
        } if actual == Some(span)
    ));
}

#[test]
fn scalar_program_block_rejects_output_index_count_mismatch_with_span() {
    let span = Span::from_offsets(SourceId::from_source_name("bad_scalar_outputs.mo"), 7, 11);

    let err = ScalarProgramBlock::with_output_indices(
        vec![vec![LinearOp::StoreOutput { src: 0 }]],
        vec![span],
        vec![0, 1],
    )
    .expect_err("explicit scalar output indices must match row count");

    assert!(matches!(
        err,
        SolveProblemShapeContractError::ScalarProgramOutputIndexMismatch {
            programs: 1,
            output_indices: 2,
            span: actual,
            ..
        } if actual == Some(span)
    ));
}

#[test]
fn y_slice_returns_none_for_p_slot_variable() {
    let layout = make_layout(&[], &[("p", vec![2])]);
    assert!(
        layout.y_slice("p").is_none(),
        "P-slot variable must not yield YSlice"
    );
}

#[test]
fn p_slice_returns_none_for_y_slot_variable() {
    let layout = make_layout(&[("x", vec![2])], &[]);
    assert!(
        layout.p_slice("x").is_none(),
        "Y-slot variable must not yield PSlice"
    );
}

#[test]
fn y_slice_returns_none_for_scalar_variable_without_shape() {
    let mut bindings = IndexMap::new();
    bindings.insert("s".to_string(), scalar_slot_y(0));
    let layout = VarLayout::from_parts_with_shapes_and_spans(
        bindings,
        IndexMap::new(),
        IndexMap::new(),
        1,
        0,
    )
    .expect("scalar variable fixture layout should satisfy shape contract");
    assert!(
        layout.y_slice("s").is_none(),
        "scalar variable with no recorded shape must not yield YSlice"
    );
}

#[test]
fn y_slice_returns_none_for_unknown_variable() {
    let layout = make_layout(&[("x", vec![2])], &[]);
    assert!(layout.y_slice("unknown").is_none());
}

fn serde_roundtrip_tensor_block_fixture() -> ComputeBlock {
    ComputeBlock {
        nodes: vec![
            serde_roundtrip_scalar_node(),
            serde_roundtrip_matmul_node(),
            serde_roundtrip_linsolve_node(),
            serde_roundtrip_map_node(),
            serde_roundtrip_affine_stencil_node(),
        ],
    }
}

fn serde_roundtrip_scalar_node() -> ComputeNode {
    ComputeNode::ScalarPrograms(
        ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_provenance(),
        )
        .expect("round-trip scalar fixture is computable"),
    )
}

fn serde_roundtrip_matmul_node() -> ComputeNode {
    ComputeNode::MatMul {
        lhs_ops: vec![
            LinearOp::Const { dst: 0, value: 2.0 },
            LinearOp::Move { dst: 1, src: 0 },
        ],
        lhs_start: 1,
        rhs_ops: vec![
            LinearOp::LoadSeed { dst: 2, index: 0 },
            LinearOp::Move { dst: 3, src: 2 },
        ],
        rhs_start: 3,
        m: 1,
        k: 1,
        n: 1,
        lhs_pattern: crate::fixture_pattern(1, 1, true),
        rhs_pattern: crate::fixture_pattern(1, 1, false),
        metadata: TensorNodeMetadata::default(),
        span: Span::DUMMY,
    }
}

fn serde_roundtrip_linsolve_node() -> ComputeNode {
    ComputeNode::LinSolve {
        setup_ops: vec![
            LinearOp::LoadP { dst: 0, index: 0 },
            LinearOp::LoadP { dst: 1, index: 1 },
            LinearOp::LoadP { dst: 2, index: 2 },
            LinearOp::LoadY { dst: 3, index: 0 },
        ],
        matrix_start: 0,
        rhs_start: 3,
        n: 2,
        next_reg: 4,
        matrix_pattern: crate::fixture_pattern(2, 2, false),
        metadata: TensorNodeMetadata::default(),
        span: Span::DUMMY,
    }
}

fn serde_roundtrip_map_node() -> ComputeNode {
    ComputeNode::Map {
        domain: test_tensor_domain(3),
        output_map: TensorOutputMap::dense_contiguous(0, &test_tensor_domain(3))
            .expect("valid dense output map"),
        base_ops: vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::StoreOutput { src: 0 },
        ],
        load_strides: Vec::new(),
        const_strides: vec![AffineStencilConstStride {
            op_position: 0,
            terms: vec![AffineStencilConstStrideTerm {
                dimension: 0,
                stride: 1.0,
            }],
        }],
        metadata: TensorNodeMetadata::default(),
        span: Span::DUMMY,
    }
}

fn serde_roundtrip_affine_stencil_node() -> ComputeNode {
    ComputeNode::AffineStencil {
        domain: test_tensor_domain(8),
        output_map: TensorOutputMap::dense_contiguous(0, &test_tensor_domain(8))
            .expect("valid dense output map"),
        base_ops: vec![
            LinearOp::LoadY { dst: 0, index: 0 },
            LinearOp::StoreOutput { src: 0 },
        ],
        load_strides: vec![AffineStencilLoadStride {
            op_position: 0,
            terms: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 1,
            }],
        }],
        const_strides: Vec::new(),
        metadata: TensorNodeMetadata::default(),
        span: Span::DUMMY,
    }
}

fn assert_tensor_node_tags_survive_json(json: &str) {
    for tag in [
        "MatMul",
        "LinSolve",
        "Map",
        "AffineStencil",
        "lhs_pattern",
        "metadata",
    ] {
        assert!(json.contains(tag), "{tag} must appear in JSON: {json}");
    }
}

fn assert_tensor_nodes_survive_roundtrip(back: &ComputeBlock) {
    assert_eq!(
        back.nodes.len(),
        5,
        "all five compute nodes must survive round-trip"
    );
    assert!(matches!(&back.nodes[0], ComputeNode::ScalarPrograms(_)));
    assert!(matches!(&back.nodes[2], ComputeNode::LinSolve { n: 2, .. }));
    assert!(matches!(&back.nodes[3], ComputeNode::Map { .. }));
    assert!(matches!(
        &back.nodes[4],
        ComputeNode::AffineStencil { domain, .. }
            if domain
                .scalar_count()
                .expect("fixture domain should have a valid scalar count")
                == 8
    ));
    assert_roundtrip_matmul_shape(&back.nodes[1]);
}

fn assert_roundtrip_matmul_shape(node: &ComputeNode) {
    let ComputeNode::MatMul {
        m: 1,
        k: 1,
        n: 1,
        lhs_pattern,
        metadata:
            TensorNodeMetadata {
                element_type: TensorElementType::Real64,
                layout: TensorLayout::RowMajorDense,
                scalar_fallback: ScalarFallback::Exact,
            },
        ..
    } = node
    else {
        panic!("round-tripped node should retain its MatMul shape and metadata");
    };
    assert!(matches!(
        lhs_pattern.view(),
        StructuralPatternView::Diagonal
    ));
}

#[test]
fn compute_block_tensor_nodes_survive_serde_roundtrip() {
    let block = serde_roundtrip_tensor_block_fixture();
    let json = serde_json::to_string(&block).expect("serialize ComputeBlock");
    assert_tensor_node_tags_survive_json(&json);

    let back: ComputeBlock = serde_json::from_str(&json).expect("deserialize ComputeBlock");
    assert_tensor_nodes_survive_roundtrip(&back);
}

#[test]
fn solve_problem_json_has_supported_schema_version() {
    let value = serde_json::to_value(SolveProblem::default()).expect("serialize SolveProblem");
    assert_eq!(
        value
            .get("schema_version")
            .and_then(serde_json::Value::as_u64),
        Some(u64::from(SOLVE_SCHEMA_VERSION))
    );

    let mut missing = value.clone();
    missing
        .as_object_mut()
        .expect("SolveProblem JSON should be object")
        .remove("schema_version");
    assert!(
        serde_json::from_value::<SolveProblem>(missing).is_err(),
        "SolveProblem JSON must carry an explicit schema_version"
    );

    for unsupported_version in [SOLVE_SCHEMA_VERSION - 1, SOLVE_SCHEMA_VERSION + 1] {
        let mut unsupported = value.clone();
        unsupported["schema_version"] = serde_json::json!(unsupported_version);
        let err = serde_json::from_value::<SolveProblem>(unsupported)
            .expect_err("unsupported SolveProblem schema version must fail");
        assert!(err.to_string().contains("unsupported Solve schema_version"));
    }
}

#[test]
fn mass_matrix_wire_format_stays_compact_and_roundtrips_sparse_entries() {
    let identity = serde_json::to_value(MassMatrix::Identity).expect("serialize identity");
    assert_eq!(identity, serde_json::json!({ "kind": "identity" }));

    let sparse = MassMatrix::Sparse {
        entries: vec![
            MassMatrixEntry {
                row: 0,
                column: 0,
                value: 2.0,
            },
            MassMatrixEntry {
                row: 1,
                column: 1,
                value: 3.0,
            },
        ],
    };
    let json = serde_json::to_string(&sparse).expect("serialize sparse mass matrix");
    let decoded: MassMatrix = serde_json::from_str(&json).expect("deserialize sparse mass matrix");

    assert_eq!(decoded, sparse);
}

#[test]
fn representative_solve_problem_json_roundtrip_preserves_schema_shape() {
    let problem = representative_solve_problem_fixture();
    let json = serde_json::to_string_pretty(&problem).expect("serialize SolveProblem");
    let decoded: SolveProblem = serde_json::from_str(&json).expect("deserialize SolveProblem");
    assert_same_json_shape(&decoded, &problem);
}

#[test]
fn solve_problem_json_requires_integrator_history_effects() {
    let mut value =
        serde_json::to_value(representative_solve_problem_fixture()).expect("serialize fixture");
    value["discrete"]
        .as_object_mut()
        .expect("discrete system is an object")
        .remove("integrator_history_effects");

    let error = serde_json::from_value::<SolveProblem>(value)
        .expect_err("integrator-history evidence must not default on the wire");
    assert!(
        error
            .to_string()
            .contains("missing field `integrator_history_effects`"),
        "unexpected omission error: {error}"
    );
}

#[test]
fn solve_problem_json_requires_post_commit_certificates() {
    let value =
        serde_json::to_value(representative_solve_problem_fixture()).expect("serialize fixture");
    for (section, field) in [
        ("discrete", "runtime_assignment_roles"),
        ("discrete", "post_commit_assignment_rhs"),
        ("discrete", "post_commit_assignment_targets"),
        ("discrete", "post_commit_assignment_runtime_rows"),
        ("events", "root_relation_refresh_roles"),
    ] {
        let mut omitted = value.clone();
        omitted[section]
            .as_object_mut()
            .expect("Solve section is an object")
            .remove(field);
        let error = serde_json::from_value::<SolveProblem>(omitted)
            .expect_err("certificate fields must not default on the wire");
        assert!(
            error
                .to_string()
                .contains(&format!("missing field `{field}`")),
            "unexpected omission error for {field}: {error}"
        );
    }
}

#[test]
fn solve_problem_shape_rejects_forged_runtime_assignment_role() {
    let mut problem = representative_solve_problem_fixture();
    problem.discrete.runtime_assignment_roles[0] = RuntimeAssignmentRole::RelationFree;
    assert!(matches!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::DiscreteCertificate {
            context: "discrete.runtime_assignment_roles",
            row: 0,
            ..
        })
    ));
}

#[test]
fn solve_problem_shape_rejects_relation_bearing_post_commit_owner() {
    let mut problem = representative_solve_problem_fixture();
    problem.discrete.post_commit_assignment_rhs = problem.discrete.runtime_assignment_rhs.clone();
    problem.discrete.post_commit_assignment_targets =
        problem.discrete.runtime_assignment_targets.clone();
    problem.discrete.post_commit_assignment_runtime_rows = vec![0];
    assert!(matches!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::DiscreteCertificate {
            context: "discrete.post_commit_assignment_runtime_rows",
            row: 0,
            ..
        })
    ));
}

#[test]
fn solve_problem_shape_rejects_forged_root_refresh_role() {
    let mut problem = representative_solve_problem_fixture();
    problem.events.root_relation_refresh_roles[0] = RootRelationRefreshRole::AlgebraicDependent;
    assert!(matches!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::DiscreteCertificate {
            context: "events.root_relation_refresh_roles",
            row: 0,
            ..
        })
    ));
}

#[test]
fn solve_problem_shape_rejects_misaligned_integrator_history_effects() {
    let mut problem = representative_solve_problem_fixture();
    problem.discrete.integrator_history_effects.clear();

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::ScalarProgramCountMismatch {
            context: "discrete.integrator_history_effects",
            expected: 1,
            actual: 0,
            span: None,
        })
    );
}

#[test]
fn solve_problem_json_rejects_omitted_layout_collections() {
    let value =
        serde_json::to_value(representative_solve_problem_fixture()).expect("serialize fixture");
    for field in ["shapes", "shape_spans"] {
        let mut omitted = value.clone();
        omitted["layout"]
            .as_object_mut()
            .expect("fixture layout is an object")
            .remove(field);
        let error = serde_json::from_value::<SolveProblem>(omitted)
            .expect_err("required layout collection must not default");
        assert!(
            error
                .to_string()
                .contains(&format!("missing field `{field}`")),
            "unexpected omission error for {field}: {error}"
        );
    }
}

#[test]
fn representative_solve_problem_json_matches_committed_golden() {
    let problem = representative_solve_problem_fixture();
    let actual = serde_json::to_value(&problem).expect("serialize representative SolveProblem");
    let expected: serde_json::Value = serde_json::from_str(REPRESENTATIVE_SOLVE_PROBLEM_GOLDEN)
        .expect("valid SolveProblem golden JSON");

    serde_json::from_value::<SolveProblem>(expected.clone())
        .expect("golden uses supported Solve schema");
    assert_eq!(actual, expected);
}

#[test]
fn representative_solve_problem_bincode_roundtrip_preserves_schema_shape() {
    let problem = representative_solve_problem_fixture();
    let bytes = bincode::serialize(&problem).expect("serialize SolveProblem as bincode");
    let decoded: SolveProblem =
        bincode::deserialize(&bytes).expect("deserialize SolveProblem from bincode");
    assert_same_json_shape(&decoded, &problem);
}

#[test]
fn reduced_chart_set_is_omitted_when_empty_and_round_trips_when_present() {
    // Empty: dropped from human-readable JSON so a model without a folding
    // first-integral group keeps byte-identical IR, yet retained by bincode so the
    // positional layout still round-trips.
    let empty = representative_continuous_system();
    let json = serde_json::to_string(&empty).expect("serialize empty continuous system");
    assert!(!json.contains("reduced_chart_set"));
    let bytes = bincode::serialize(&empty).expect("serialize empty as bincode");
    let decoded: ContinuousSolveSystem =
        bincode::deserialize(&bytes).expect("deserialize empty from bincode");
    assert!(decoded.reduced_chart_set.charts.is_empty());

    // Present: a two-chart set (a primary and its mirror) is written to JSON and
    // round-tripped by both formats without loss. The primary chart (index zero)
    // carries no executable plan; the alternate carries one.
    let mut present = representative_continuous_system();
    present.reduced_chart_set = ReducedChartSet {
        charts: vec![
            ReducedChart {
                independent_y_indices: vec![3],
                dependent_y_indices: vec![2],
                trial_rcond: 1.0,
                trial_singular_threshold: 4.440892098500626e-16,
                plan: None,
            },
            ReducedChart {
                independent_y_indices: vec![2],
                dependent_y_indices: vec![3],
                trial_rcond: 0.0,
                trial_singular_threshold: 4.440892098500626e-16,
                plan: Some(ReducedChartPlan::default()),
            },
        ],
        exchanges: Vec::new(),
    };
    let json = serde_json::to_string(&present).expect("serialize present continuous system");
    assert!(json.contains("reduced_chart_set"));
    // A mirror set carries no exchange coverage, so the record stays out of JSON.
    assert!(!json.contains("exchanges"));
    // A partition-only chart omits its plan from JSON; an alternate keeps it, so a
    // model that predates the field stays byte-identical while the alternate gains
    // exactly one executable kernel.
    let primary_only =
        serde_json::to_string(&present.reduced_chart_set.charts[0]).expect("serialize primary");
    assert!(!primary_only.contains("plan"));
    let alternate_only =
        serde_json::to_string(&present.reduced_chart_set.charts[1]).expect("serialize alternate");
    assert!(alternate_only.contains("\"plan\""));

    // Both formats round-trip the present set without loss: re-serializing the
    // decoded system reproduces the original bytes exactly.
    let from_json: ContinuousSolveSystem =
        serde_json::from_str(&json).expect("deserialize present from json");
    assert_eq!(
        serde_json::to_string(&from_json).expect("re-serialize present from json"),
        json
    );
    let bytes = bincode::serialize(&present).expect("serialize present as bincode");
    let from_bincode: ContinuousSolveSystem =
        bincode::deserialize(&bytes).expect("deserialize present from bincode");
    assert_eq!(
        bincode::serialize(&from_bincode).expect("re-serialize present from bincode"),
        bytes
    );

    // An exchange coverage record is written and round-trips through both formats.
    present.reduced_chart_set.exchanges = vec![
        ChartExchange {
            dependent: ChartCoordinate {
                variable: "x".to_string(),
                scalar: 0,
            },
            incoming: ChartCoordinate {
                variable: "y".to_string(),
                scalar: 0,
            },
            status: ChartExchangeStatus::Issued { chart: 1 },
        },
        ChartExchange {
            dependent: ChartCoordinate {
                variable: "x".to_string(),
                scalar: 0,
            },
            incoming: ChartCoordinate {
                variable: "z".to_string(),
                scalar: 0,
            },
            status: ChartExchangeStatus::WithheldByCap,
        },
    ];
    let json = serde_json::to_string(&present).expect("serialize exchange coverage");
    assert!(json.contains("\"exchanges\""));
    let from_json: ContinuousSolveSystem =
        serde_json::from_str(&json).expect("deserialize exchange coverage from json");
    assert_eq!(
        from_json.reduced_chart_set.exchanges,
        present.reduced_chart_set.exchanges
    );
    let bytes = bincode::serialize(&present).expect("serialize exchange coverage as bincode");
    let from_bincode: ContinuousSolveSystem =
        bincode::deserialize(&bytes).expect("deserialize exchange coverage from bincode");
    assert_eq!(
        from_bincode.reduced_chart_set.exchanges,
        present.reduced_chart_set.exchanges
    );
}

#[test]
fn solve_problem_shape_contract_rejects_bad_schema_version() {
    let mut problem = representative_solve_problem_fixture();
    problem.schema_version = SOLVE_SCHEMA_VERSION + 1;

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::SchemaVersion {
            actual: SOLVE_SCHEMA_VERSION + 1,
            expected: SOLVE_SCHEMA_VERSION,
        })
    );
}

#[test]
fn structured_discrete_map_has_one_checked_compact_target_owner() {
    let mut problem = representative_solve_problem_fixture();
    let (block, update) = structured_discrete_fixture(scalar_slot_y(0));
    problem.discrete.structured_rhs = block;
    problem.discrete.structured_updates = vec![update];

    assert_eq!(
        problem.discrete.structured_assignments(0).unwrap(),
        vec![(scalar_slot_y(0), 0), (scalar_slot_y(1), 1)]
    );
    problem.validate_shape_contract().unwrap();
}

#[test]
fn parameter_epoch_inventory_includes_the_structured_storage_image() {
    let mut problem = representative_solve_problem_fixture();
    let first = problem.layout.p_scalars();
    problem.layout = make_layout_with_private_parameters(
        &[("x", vec![1]), ("y", vec![1]), ("hold.y", vec![1])],
        &[("p", vec![1]), ("__pre__.hold.y", vec![1])],
        5,
    );
    let (block, update) = structured_discrete_fixture(scalar_slot_p(first));
    problem.discrete.structured_rhs = block;
    problem.discrete.structured_updates = vec![update];
    let writes = problem.parameter_epoch_writes().unwrap();
    assert!(writes.contains(&first) && writes.contains(&(first + 1)));
    assert!(!writes.contains(&(first + 2)));

    problem.discrete.structured_updates[0].node_index += 1;
    assert!(problem.parameter_epoch_writes().is_none());
}

#[test]
fn structured_discrete_shape_rejects_unclaimed_compute_nodes() {
    let mut problem = representative_solve_problem_fixture();
    let (block, _) = structured_discrete_fixture(scalar_slot_y(0));
    problem.discrete.structured_rhs = block;

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::ScalarProgramCountMismatch {
            context: "discrete.structured_updates",
            expected: 1,
            actual: 0,
            span: None,
        })
    );
}

#[test]
fn structured_discrete_shape_rejects_parallel_scalar_target_owner() {
    let mut problem = representative_solve_problem_fixture();
    let (block, update) = structured_discrete_fixture(scalar_slot_y(2));
    problem.discrete.structured_rhs = block;
    problem.discrete.structured_updates = vec![update];

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::StructuredDiscreteUpdate {
            update_index: 0,
            node_index: 0,
            detail: "target is also owned by a scalar discrete update",
            span: None,
        })
    );
}

#[test]
fn solve_problem_shape_contract_rejects_duplicate_clock_activation_lanes() {
    let mut problem = representative_solve_problem_fixture();
    problem
        .clocks
        .periodic_event_schedules
        .push(problem.clocks.periodic_event_schedules[0].clone());
    problem.clocks.activation_parameter_indices = vec![0, 0];

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::DuplicateIndex {
            context: "clocks.activation_parameter_indices",
            index: 0,
            span: None,
        })
    );
}

/// A state load outside the layout is a construction defect, not a runtime
/// surprise: forward-mode AD offsets the parameter seeds by `y_scalars`, so an
/// unowned `Y` index aliases derivative columns instead of adding one.
#[test]
fn solve_problem_shape_contract_rejects_state_load_outside_layout() {
    let mut problem = representative_solve_problem_fixture();
    problem.continuous.residual = ComputeBlock::from_scalar_program_block(
        ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadY { dst: 0, index: 9 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_provenance(),
        )
        .expect("unowned state load fixture is computable"),
    );

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::VariableIndexOutOfBounds {
            context: "continuous.residual",
            storage: "Y",
            index: 9,
            extent: 3,
            span: Some(fixture_span()),
        })
    );
}

/// A runtime-indexed parameter load is clamped into its complete run, so the
/// whole run — not just its base — must be addressable.
#[test]
fn solve_problem_shape_contract_rejects_parameter_run_outside_layout() {
    let mut problem = representative_solve_problem_fixture();
    problem.continuous.residual = ComputeBlock::from_scalar_program_block(
        ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 0.0 },
                LinearOp::LoadIndexedP {
                    dst: 1,
                    base: 1,
                    count: 5,
                    index: 0,
                },
                LinearOp::StoreOutput { src: 1 },
            ]],
            fixture_provenance(),
        )
        .expect("unowned parameter run fixture is computable"),
    );

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::VariableIndexOutOfBounds {
            context: "continuous.residual",
            storage: "P",
            index: 5,
            extent: 5,
            span: Some(fixture_span()),
        })
    );
}

#[test]
fn solve_problem_shape_contract_rejects_rectangular_projection_block() {
    let mut problem = representative_solve_problem_fixture();
    let mut blocks = problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .to_vec();
    blocks[0].y_indices.clear();
    problem.continuous.algebraic_projection_plan.blocks = blocks.into();

    assert_eq!(
        problem.validate_shape_contract(),
        Err(
            SolveProblemShapeContractError::ProjectionBlockShapeMismatch {
                context: "continuous.algebraic_projection_plan",
                row_count: 1,
                unknown_count: 0,
                span: None,
            }
        )
    );
}

#[test]
fn solve_problem_shape_contract_rejects_a_non_algebraic_implicit_target() {
    let mut problem = representative_solve_problem_fixture();
    let mut targets = problem
        .continuous
        .implicit_row_targets
        .scalar_targets()
        .to_vec();
    targets[0] = Some(scalar_slot_y(0));
    problem.continuous.implicit_row_targets = targets.into();

    let error = problem
        .validate_shape_contract()
        .expect_err("an implicit algebraic row cannot target a state slot");
    assert!(
        matches!(
            &error,
            SolveProblemShapeContractError::ContinuousRefreshOwner { detail }
                if detail == "continuous implicit projection row/target pair disagrees with its target owner"
        ),
        "unexpected precise shape rejection: {error:?}"
    );
}

#[test]
fn solve_problem_shape_contract_rejects_a_projection_target_mismatch() {
    let mut problem = representative_solve_problem_fixture();
    let mut blocks = problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .to_vec();
    blocks[0].y_indices[0] = 0;
    problem.continuous.algebraic_projection_plan.blocks = blocks.into();

    let error = problem
        .validate_shape_contract()
        .expect_err("the projection target must match the row's authoritative target");
    assert!(
        matches!(
            &error,
            SolveProblemShapeContractError::ContinuousRefreshOwner { detail }
                if detail == "continuous implicit projection row/target pair disagrees with its target owner"
        ),
        "unexpected precise shape rejection: {error:?}"
    );
}

#[test]
fn solve_problem_shape_contract_rejects_duplicate_initial_projection_unknown() {
    let mut input = representative_solve_problem_fixture()
        .initialization
        .into_input();
    input.projection_plan = InitializationProjectionPlan {
        iterates_discretes: false,
        blocks: vec![InitializationProjectionBlock {
            rows: vec![0, 0],
            unknowns: vec![scalar_slot_y(1), scalar_slot_y(1)],
            scales: vec![InitializationUnknownScale::Solver; 2],
        }],
    };
    assert!(InitializationSolveSystem::construct(input).is_err());
}

#[test]
fn solve_problem_shape_contract_rejects_unaligned_root_relation_memory() {
    let mut problem = representative_solve_problem_fixture();
    problem.events.root_relation_memory_targets.clear();

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::ScalarProgramCountMismatch {
            context: "events.root_relation_memory_targets",
            expected: 1,
            actual: 0,
            span: None,
        })
    );
}

#[test]
fn solve_problem_shape_contract_rejects_unaligned_root_zero_domains() {
    let mut problem = representative_solve_problem_fixture();
    problem.events.root_zero_domains.clear();

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::ScalarProgramCountMismatch {
            context: "events.root_zero_domains",
            expected: 1,
            actual: 0,
            span: None,
        })
    );
}

#[test]
fn solve_problem_shape_contract_rejects_duplicate_delay_parameter_slots() {
    let mut problem = representative_solve_problem_fixture();
    let delay_rows = ScalarProgramBlock::with_source_span(
        vec![
            vec![
                LinearOp::Const { dst: 0, value: 0.1 },
                LinearOp::StoreOutput { src: 0 },
            ],
            vec![
                LinearOp::Const { dst: 0, value: 0.2 },
                LinearOp::StoreOutput { src: 0 },
            ],
        ],
        fixture_provenance(),
    )
    .expect("delay scalar fixture is computable");
    problem.events.delays.source_rhs = delay_rows.clone();
    problem.events.delays.delay_time_rhs = delay_rows.clone();
    problem.events.delays.delay_max_rhs = delay_rows;
    problem.events.delays.value_parameter_indices = vec![0, 0];
    problem.events.delays.source_is_discrete = vec![false, false];

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::DuplicateIndex {
            context: "events.delays.value_parameter_indices",
            index: 0,
            span: None,
        })
    );
}

#[test]
fn solve_problem_shape_contract_requires_terminal_parameter_index() {
    let mut problem = representative_solve_problem_fixture();
    problem.events.has_terminal_event = true;

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::ScalarProgramCountMismatch {
            context: "solve_layout.terminal_event_parameter_index",
            expected: 1,
            actual: 0,
            span: None,
        })
    );
}

#[test]
fn solve_problem_shape_contract_rejects_zero_tensor_dimension() {
    let mut problem = representative_solve_problem_fixture();
    problem.continuous.derivative_rhs = ComputeBlock {
        nodes: vec![ComputeNode::LinSolve {
            setup_ops: Vec::new(),
            matrix_start: 0,
            rhs_start: 0,
            n: 0,
            next_reg: 0,
            matrix_pattern: crate::fixture_pattern(0, 0, false),
            metadata: TensorNodeMetadata::default(),
            span: Span::DUMMY,
        }],
    };

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::ZeroTensorDimension {
            context: "continuous.derivative_rhs".to_string(),
            node_index: 0,
            dimension: "LinSolve",
            span: Span::DUMMY,
        })
    );
}

#[test]
fn solve_problem_shape_contract_rejects_zero_step_tensor_domain() {
    let mut problem = representative_solve_problem_fixture();
    problem.continuous.derivative_rhs = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            domain: StructuredIndexDomain {
                binders: vec![StructuredIndexBinder {
                    provenance: rumoca_core::IndexBinderProvenance::Generated,
                    id: 0,
                    display_name: "i".to_string(),
                    lower: 1,
                    upper: 3,
                    step: 0,
                }],
            },
            output_map: TensorOutputMap {
                start: 0,
                strides: Vec::new(),
            },
            base_ops: vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            load_strides: Vec::new(),
            const_strides: Vec::new(),
            metadata: TensorNodeMetadata::default(),
            span: Span::DUMMY,
        }],
    };

    assert_eq!(
        problem.validate_shape_contract(),
        Err(SolveProblemShapeContractError::StructuredIndexDomain {
            context: "continuous.derivative_rhs".to_string(),
            node_index: 0,
            dimension: "Map",
            error: StructuredIndexDomainError::ZeroStep {
                binder_id: 0,
                display_name: "i".to_string(),
            },
            span: Span::DUMMY,
        })
    );
}

#[test]
fn solve_model_variable_scale_combines_nominal_and_start_magnitude() {
    let model = SolveModel {
        initial_y: vec![1.0e6, 1.0e-12, f64::NAN].into(),
        solver_nominals: vec![2.0, 1.0e-9, -1.0],
        ..SolveModel::default()
    };

    assert_eq!(model.solver_variable_scale(0), 1.0e6);
    assert_eq!(model.solver_variable_scale(1), 1.0e-9);
    assert_eq!(model.solver_variable_scale(2), 1.0);
    assert_eq!(model.solver_variable_scale(3), 1.0);
}

/// SOLVE-C57: a minimal discrete system with one clock-owned scalar row and
/// no issued clock-partition step.
fn clocked_scalar_discrete_fixture() -> DiscreteSolveSystem {
    clocked_scalar_discrete_fixture_rows(1)
}

/// The same fixture with `rows` clock-owned scalar rows, all on one clock.
fn clocked_scalar_discrete_fixture_rows(rows: usize) -> DiscreteSolveSystem {
    let clock = SolveClockPartition {
        periodic_event_schedules: vec![
            PeriodicEventSchedule::from_seconds(0.1, 0.0).expect("fixture clock lattice is exact"),
        ],
        activation_parameter_indices: vec![1],
    }
    .periodic_clock_id(0)
    .expect("fixture clock identity resolves");
    DiscreteSolveSystem {
        rhs: ScalarProgramBlock::with_source_span(
            (0..rows)
                .map(|row| {
                    vec![
                        LinearOp::LoadP { dst: 0, index: row },
                        LinearOp::StoreOutput { src: 0 },
                    ]
                })
                .collect(),
            fixture_provenance(),
        )
        .expect("clocked discrete fixture rows are computable"),
        update_targets: (0..rows).map(scalar_slot_p).collect(),
        row_roles: vec![DiscreteRowRole::Equation; rows],
        pre_modes: vec![DiscreteEventPreMode::EventEntry; rows],
        observation_refresh: vec![false; rows],
        integrator_history_effects: vec![IntegratorHistoryEffect::Restart; rows],
        clock_owners: vec![Some(clock); rows],
        ..DiscreteSolveSystem::default()
    }
}

#[test]
fn clock_partition_order_requires_a_step_for_every_clock_owned_row() {
    let discrete = clocked_scalar_discrete_fixture();
    let error = discrete
        .validate_clock_partition_order()
        .expect_err("a clock-owned row without an issued step must be rejected");
    assert!(
        error
            .to_string()
            .contains("clock-owned scalar row has no issued step"),
        "unexpected rejection: {error}"
    );
}

#[test]
fn clock_partition_order_accepts_exact_coverage_and_rejects_duplicates() {
    let mut discrete = clocked_scalar_discrete_fixture();
    discrete.clock_partition_order = vec![ClockPartitionStep::ScalarRows {
        start_row: 0,
        count: 1,
    }];
    discrete
        .validate_clock_partition_order()
        .expect("exact coverage is valid");
    discrete
        .clock_partition_order
        .push(ClockPartitionStep::ScalarRows {
            start_row: 0,
            count: 1,
        });
    let error = discrete
        .validate_clock_partition_order()
        .expect_err("a row scheduled twice must be rejected");
    assert!(
        error.to_string().contains("scalar row scheduled twice"),
        "unexpected rejection: {error}"
    );
}

#[test]
fn clock_partition_order_rejects_steps_naming_unclocked_producers() {
    let mut discrete = clocked_scalar_discrete_fixture();
    discrete.clock_owners = vec![None];
    discrete.clock_partition_order = vec![ClockPartitionStep::ScalarRows {
        start_row: 0,
        count: 1,
    }];
    let error = discrete
        .validate_clock_partition_order()
        .expect_err("a step naming an unclocked row must be rejected");
    assert!(
        error
            .to_string()
            .contains("scalar step names an unclocked row"),
        "unexpected rejection: {error}"
    );
}

/// SOLVE-C57 design §4 row 6 / §2.2: a target owned by a DAE-C21/SOLVE-C55
/// model-event transaction is excluded from clock-partition admission. The
/// transaction is that target's owner, so the clock partition neither needs
/// nor may issue a step for it — a C57 producer consumes its committed value
/// instead. Both halves are checked: the exclusion is not a coverage failure,
/// and claiming the target is a typed rejection rather than a second owner.
#[test]
fn clock_partition_order_excludes_transaction_owned_producers() {
    // The transaction's target is a two-element tensor, so it owns rows 0..2.
    let mut discrete = clocked_scalar_discrete_fixture_rows(2);
    discrete.event_transactions = vec![event_transaction_fixture()];
    discrete
        .validate_clock_partition_order()
        .expect("a transaction-owned row needs no clock-partition step");

    discrete.clock_partition_order = vec![ClockPartitionStep::ScalarRows {
        start_row: 0,
        count: 2,
    }];
    let error = discrete
        .validate_clock_partition_order()
        .expect_err("a step claiming a transaction-owned row must be rejected");
    assert!(
        error
            .to_string()
            .contains("scalar step names a transaction-owned row"),
        "unexpected rejection: {error}"
    );
}

fn single_pass_clock_problem() -> SolveProblem {
    let mut problem = SolveProblem::default();
    problem.clocks.periodic_event_schedules = vec![
        PeriodicEventSchedule::from_seconds(0.1, 0.0).expect("fixture clock lattice is exact"),
    ];
    problem
}

#[test]
fn single_pass_clock_certificate_admits_one_ordered_clocked_partition() {
    let mut problem = single_pass_clock_problem();
    assert!(problem.single_pass_clock_partition());
    let clock = problem
        .clocks
        .periodic_clock_id(0)
        .expect("fixture clock resolves");
    problem.discrete.guarded_assignments = vec![
        GuardedAssignmentProgram::checked(
            guarded_range_program(1),
            fixture_provenance(),
            [(scalar_slot_p(0), 1)],
            DiscreteRowRole::Equation,
            DiscreteEventPreMode::FollowCurrent,
            false,
            IntegratorHistoryEffect::Preserve,
            vec![clock],
        )
        .expect("guarded fixture is valid"),
    ];
    problem.discrete.clock_partition_order =
        vec![ClockPartitionStep::GuardedAssignment { program_index: 0 }];
    assert!(problem.single_pass_clock_partition());
    problem.discrete.clock_partition_order.clear();
    assert!(
        !problem.single_pass_clock_partition(),
        "a clocked producer without an issued step is not certified"
    );
    problem.discrete.clock_partition_order = vec![
        ClockPartitionStep::GuardedAssignment { program_index: 0 },
        ClockPartitionStep::GuardedAssignment { program_index: 0 },
    ];
    assert!(
        !problem.single_pass_clock_partition(),
        "a repeated producer is not a single acyclic order"
    );
}

#[test]
fn single_pass_clock_certificate_rejects_non_single_clock_shapes() {
    let mut problem = single_pass_clock_problem();
    problem.clocks.periodic_event_schedules.push(
        PeriodicEventSchedule::from_seconds(0.2, 0.0).expect("fixture clock lattice is exact"),
    );
    assert!(!problem.single_pass_clock_partition());

    let mut problem = single_pass_clock_problem();
    problem.discrete.event_transactions = vec![event_transaction_fixture()];
    assert!(!problem.single_pass_clock_partition());

    let mut problem = single_pass_clock_problem();
    problem.discrete.clock_owners = vec![Some(
        problem
            .clocks
            .periodic_clock_id(0)
            .expect("fixture clock resolves"),
    )];
    assert!(!problem.single_pass_clock_partition());

    let mut problem = single_pass_clock_problem();
    problem.events.root_conditions = ScalarProgramBlock::with_source_span(
        vec![vec![
            LinearOp::Const { dst: 0, value: 0.0 },
            LinearOp::StoreOutput { src: 0 },
        ]],
        fixture_provenance(),
    )
    .expect("fixture root is computable");
    assert!(!problem.single_pass_clock_partition());

    let mut problem = single_pass_clock_problem();
    problem.events.delays.value_parameter_indices = vec![0];
    assert!(!problem.single_pass_clock_partition());
}

#[test]
fn empty_alternate_charts_are_omitted_from_serialization() {
    let block = AlgebraicProjectionBlock {
        rows: vec![0, 1],
        y_indices: vec![0, 1, 2],
        tearing: Some(BlockTearing {
            tear_y_indices: vec![0],
            residual_rows: vec![0],
            causal_steps: vec![CausalStep {
                row: 1,
                y_index: 1,
                ..Default::default()
            }],
        }),
        alternate_charts: Vec::new(),
    };
    let value = serde_json::to_value(&block).expect("block serializes");
    let map = value.as_object().expect("a block is a JSON object");
    assert!(
        !map.contains_key("alternate_charts"),
        "an empty alternate-chart set must not appear in the serialized block: {value}"
    );
    // A block carrying only the pre-existing fields is the byte-identical shape.
    let legacy = serde_json::json!({
        "rows": [0, 1],
        "y_indices": [0, 1, 2],
        "tearing": {
            "tear_y_indices": [0],
            "residual_rows": [0],
            "causal_steps": [{ "row": 1, "y_index": 1 }],
        },
    });
    assert_eq!(
        value, legacy,
        "an empty alternate-chart set changed the serialized block shape"
    );
    let restored: AlgebraicProjectionBlock =
        serde_json::from_value(value).expect("block deserializes");
    assert_eq!(
        restored, block,
        "serialization round-trip must preserve the block"
    );
    // A block whose serialization predates the field still deserializes.
    let restored_legacy: AlgebraicProjectionBlock =
        serde_json::from_value(legacy).expect("a block without the field deserializes");
    assert!(
        restored_legacy.alternate_charts.is_empty(),
        "a missing alternate-chart set must default to empty"
    );
}

#[test]
fn nonempty_alternate_charts_are_serialized() {
    let block = AlgebraicProjectionBlock {
        rows: vec![0],
        y_indices: vec![0, 1],
        tearing: Some(BlockTearing {
            tear_y_indices: vec![0],
            residual_rows: vec![0],
            causal_steps: vec![],
        }),
        alternate_charts: vec![BlockTearing {
            tear_y_indices: vec![1],
            residual_rows: vec![0],
            causal_steps: vec![],
        }],
    };
    let value = serde_json::to_value(&block).expect("block serializes");
    assert!(
        value
            .as_object()
            .expect("a block is a JSON object")
            .contains_key("alternate_charts"),
        "a non-empty alternate-chart set must be serialized: {value}"
    );
    let restored: AlgebraicProjectionBlock =
        serde_json::from_value(value).expect("block deserializes");
    assert_eq!(
        restored, block,
        "serialization round-trip must preserve the block"
    );
}

/// An ES016 fact is omitted from human-readable Solve IR when absent, and
/// round-trips both ways when present.
#[test]
fn unlocalizable_guards_round_trip_and_are_omitted_when_empty() {
    let empty = representative_continuous_system();
    let json = serde_json::to_value(&empty).expect("serialize");
    assert!(json.get("unlocalizable_guards").is_none());
    let mut guarded = empty;
    guarded.unlocalizable_guards = vec![UnlocalizableGuard {
        y_indices: vec![0],
        relation: "V0*v_in > vps".to_string(),
        unknown_names: "`v_out`, `v_in`".to_string(),
    }];
    let text = serde_json::to_string(&guarded).expect("serialize");
    let back: ContinuousSolveSystem = serde_json::from_str(&text).expect("deserialize");
    assert_eq!(back.unlocalizable_guards, guarded.unlocalizable_guards);
    assert_eq!(
        UnlocalizableGuard::covering(&back.unlocalizable_guards, 0)
            .map(|guard| guard.relation.as_str()),
        Some("V0*v_in > vps")
    );
    assert!(UnlocalizableGuard::covering(&back.unlocalizable_guards, 1).is_none());
}

#[test]
fn state_coordinate_is_named_by_its_source_and_omitted_when_absent() {
    let value = SolveStateCoordinate {
        variable: "mass.s".to_string(),
        derivative_order: 0,
    };
    let rate = SolveStateCoordinate {
        derivative_order: 2,
        ..value.clone()
    };
    assert_eq!(value.source_name(), "mass.s");
    assert_eq!(rate.source_name(), "der(der(mass.s))");

    let mut meta = SolveVariableMeta {
        name: "$state_coordinates[1]".to_string(),
        source_span: Span::DUMMY,
        role: "state".to_string(),
        is_state: true,
        value_type: None,
        variability: None,
        time_domain: None,
        unit: None,
        start: None,
        min: None,
        max: None,
        nominal: None,
        fixed: None,
        description: None,
        state_coordinate: None,
        phasor: None,
    };
    let plain = serde_json::to_string(&meta).expect("serialize plain metadata");
    assert!(!plain.contains("\"state_coordinate\""));
    meta.state_coordinate = Some(rate.clone());
    let charted = serde_json::to_string(&meta).expect("serialize charted metadata");
    let back: SolveVariableMeta = serde_json::from_str(&charted).expect("decode metadata");
    assert_eq!(back.state_coordinate, Some(rate));
    let decoded: SolveVariableMeta = serde_json::from_str(&plain).expect("decode plain");
    assert_eq!(decoded.state_coordinate, None);
}

#[test]
fn an_event_iteration_run_reports_the_clock_of_its_owner() {
    let discrete = DiscreteSolveSystem {
        clock_owners: vec![None],
        ..DiscreteSolveSystem::default()
    };
    let run = |owner| EventIterationRun {
        variable: 0,
        pre_binding_start: 0,
        owner,
    };
    assert_eq!(
        discrete.event_iteration_run_clocks(&run(EventIterationOwner::Hold)),
        Ok(Vec::new())
    );
    assert_eq!(
        discrete.event_iteration_run_clocks(&run(EventIterationOwner::ScalarRows { start_row: 0 })),
        Ok(Vec::new())
    );
    assert!(
        discrete
            .event_iteration_run_clocks(&run(EventIterationOwner::ScalarRows { start_row: 1 }))
            .is_err()
    );
    assert!(
        discrete
            .event_iteration_run_clocks(&run(EventIterationOwner::GuardedAssignment {
                program_index: 0,
                target_range_index: 0,
            }))
            .is_err()
    );
}

#[test]
fn scalar_output_cursor_preserves_dense_sparse_empty_and_overflow_placement() {
    let dense = ScalarProgramBlock::with_program_spans(
        vec![guarded_range_program(3)],
        vec![fixture_span()],
    )
    .unwrap();
    let sparse = ScalarProgramBlock::with_output_indices(
        vec![guarded_range_program(3)],
        vec![fixture_span()],
        vec![9, 2, 6],
    )
    .unwrap();
    for block in [dense, sparse, ScalarProgramBlock::default()] {
        let wire = serde_json::to_string(&block).unwrap();
        let replay: ScalarProgramBlock = serde_json::from_str(&wire).unwrap();
        for source in [&block, &replay] {
            for cursor in [0, 4, 12] {
                let outputs = source
                    .compute_block_output_indices("cursor", 0, cursor)
                    .unwrap();
                let expected = outputs
                    .iter()
                    .copied()
                    .max()
                    .map_or(cursor, |index| cursor.max(index + 1));
                assert_eq!(
                    source
                        .advance_compute_block_output_cursor("cursor", 0, cursor)
                        .unwrap(),
                    expected
                );
            }
        }
    }
    let dense = ScalarProgramBlock::with_program_spans(
        vec![guarded_range_program(1)],
        vec![fixture_span()],
    )
    .unwrap();
    assert!(matches!(
        dense.advance_compute_block_output_cursor("cursor", 0, usize::MAX),
        Err(SolveProblemShapeContractError::OutputIndexOverflow { .. })
    ));
    assert_eq!(
        ScalarProgramBlock::default()
            .advance_compute_block_output_cursor("cursor", 0, usize::MAX)
            .unwrap(),
        usize::MAX
    );
    assert!(matches!(
        ScalarProgramBlock::with_output_indices(
            vec![guarded_range_program(1)],
            vec![fixture_span()],
            vec![usize::MAX],
        ),
        Err(SolveProblemShapeContractError::OutputIndexOverflow { .. })
    ));
}

#[test]
fn a_real_format_issues_a_constant_as_it_holds_it() {
    let binary32 = SolveRealFormat::Binary32;
    let tenth = binary32.issue(0.1).expect("0.1 fits binary32");
    assert_eq!((tenth as f32).to_bits(), 0x3DCC_CCCD);
    assert_ne!(tenth, 0.1, "binary32 rounds 0.1");
    let subnormal = binary32.issue(1.0e-40).expect("a binary32 subnormal");
    assert!(subnormal > 0.0 && (subnormal as f32).is_subnormal());
    let overflow = binary32.issue(1.0e39).expect_err("1e39 is beyond binary32");
    assert_eq!(overflow.value, 1.0e39);
    assert!(binary32.issue(f64::INFINITY).unwrap().is_infinite());
    assert!(binary32.issue(f64::NAN).unwrap().is_nan());
    assert_eq!(SolveRealFormat::Binary64.issue(0.1), Ok(0.1));
    assert!(binary32.represents(tenth) && !binary32.represents(0.1));
    assert!(binary32.represents(-0.0) && binary32.represents(f64::NAN));
    assert!(SolveRealFormat::Binary64.represents(0.1));
}

/// The first `Const` op found in a JSON Solve problem.
fn first_constant(value: &mut serde_json::Value) -> Option<&mut serde_json::Value> {
    match value {
        serde_json::Value::Object(map) => {
            if map.contains_key("Const") {
                return map.get_mut("Const");
            }
            map.values_mut().find_map(first_constant)
        }
        serde_json::Value::Array(items) => items.iter_mut().find_map(first_constant),
        _ => None,
    }
}

#[test]
fn a_problem_refuses_a_row_constant_its_arithmetic_cannot_hold() {
    let mut json: serde_json::Value = serde_json::from_str(REPRESENTATIVE_SOLVE_PROBLEM_GOLDEN)
        .expect("valid SolveProblem golden JSON");
    json["row_arithmetic"]["real_format"] = serde_json::json!("binary32");
    serde_json::from_value::<SolveProblem>(json.clone())
        .expect("the golden's constants are binary32 values");
    first_constant(&mut json).expect("the golden has a constant")["value"] = serde_json::json!(0.1);
    let error = serde_json::from_value::<SolveProblem>(json)
        .expect_err("0.1 is not a binary32 value")
        .to_string();
    assert!(error.contains("is not a Binary32 value"), "{error}");
}
