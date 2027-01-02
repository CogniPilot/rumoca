use rumoca_core::{SourceId, Span, StructuredIndexBinder, StructuredIndexDomain};

use crate::{
    AffineStencilConstStride, AffineStencilConstStrideTerm, AffineStencilIndexStrideTerm,
    AffineStencilLoadStride, ComputeBlock, ComputeNode, LinearOp, ScalarProgramBlock, SolveProblem,
    SolveProblemShapeContractError, TensorNodeMetadata, TensorOutputMap, TensorOutputMapError,
};

fn test_domain(count: usize) -> StructuredIndexDomain {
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
    Span::from_offsets(SourceId::from_source_name(file!()), 0, 1)
}

fn provenance(span: Span) -> rumoca_core::ProvenanceSpan {
    span.require_provenance("Solve compute-block fixture")
        .expect("fixture span is source-backed")
}

fn tensor_node(output_width: usize) -> ComputeNode {
    ComputeNode::MatMul {
        lhs_ops: vec![LinearOp::Const { dst: 0, value: 1.0 }],
        lhs_start: 0,
        rhs_ops: vec![LinearOp::Const { dst: 1, value: 2.0 }],
        rhs_start: 1,
        m: 1,
        k: 1,
        n: output_width,
        lhs_pattern: crate::fixture_pattern(1, 1, false),
        rhs_pattern: crate::fixture_pattern(1, output_width, false),
        metadata: TensorNodeMetadata::default(),
        span: Span::DUMMY,
    }
}

fn wide_2d_domain() -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![
            StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper: 2,
                step: 1,
            },
            StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 1,
                display_name: "j".to_string(),
                lower: 1,
                upper: i64::MAX,
                step: 1,
            },
            StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 2,
                display_name: "k".to_string(),
                lower: 1,
                upper: 2,
                step: 1,
            },
        ],
    }
}

fn linsolve_node() -> ComputeNode {
    ComputeNode::LinSolve {
        setup_ops: vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::Const { dst: 1, value: 2.0 },
        ],
        matrix_start: 0,
        rhs_start: 1,
        n: 1,
        next_reg: 2,
        matrix_pattern: crate::fixture_pattern(1, 1, false),
        metadata: TensorNodeMetadata::default(),
        span: Span::DUMMY,
    }
}

fn map_node() -> ComputeNode {
    let domain = test_domain(3);
    ComputeNode::Map {
        output_map: TensorOutputMap::dense_contiguous(0, &domain).expect("valid dense output map"),
        domain,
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

fn stencil_node() -> ComputeNode {
    let domain = test_domain(8);
    ComputeNode::AffineStencil {
        output_map: TensorOutputMap::dense_contiguous(0, &domain).expect("valid dense output map"),
        domain,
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

fn scalar_node(output_indices: Vec<usize>) -> ComputeNode {
    ComputeNode::ScalarPrograms(
        ScalarProgramBlock::with_output_indices(
            vec![vec![
                LinearOp::Const { dst: 0, value: 3.0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            vec![fixture_span()],
            output_indices,
        )
        .expect("scalar fixture metadata should match row count"),
    )
}

#[test]
fn compute_block_len_places_mixed_scalar_and_tensor_outputs() {
    let tensor = tensor_node(2);
    let scalar = ComputeNode::ScalarPrograms(
        ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 3.0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            provenance(fixture_span()),
        )
        .expect("scalar fixture is computable"),
    );
    let block = ComputeBlock {
        nodes: vec![tensor.clone(), scalar, tensor],
    };

    assert_eq!(block.len(), Ok(5));
}

#[test]
fn compute_block_len_advances_after_absolute_sparse_scalar_outputs() {
    let tensor = tensor_node(1);
    let block = ComputeBlock {
        nodes: vec![tensor.clone(), scalar_node(vec![3]), tensor],
    };

    assert_eq!(block.len(), Ok(5));
}

#[test]
fn compute_block_len_reports_negative_tensor_output_map_with_span() {
    let span = Span::from_offsets(SourceId::from_source_name("bad_tensor_output.mo"), 4, 9);
    let block = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            domain: test_domain(2),
            output_map: TensorOutputMap {
                start: 0,
                strides: vec![AffineStencilIndexStrideTerm {
                    dimension: 0,
                    stride: -1,
                }],
            },
            base_ops: vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            load_strides: Vec::new(),
            const_strides: Vec::new(),
            metadata: TensorNodeMetadata::default(),
            span,
        }],
    };

    assert_eq!(
        block.len(),
        Err(
            SolveProblemShapeContractError::TensorOutputMapNegativeIndex {
                context: "ComputeBlock::len".to_string(),
                node_index: 0,
                dimension: "Map",
                value: -1,
                span,
            }
        )
    );
}

#[test]
fn compute_block_len_rejects_matmul_output_count_overflow_with_span() {
    let span = Span::from_offsets(SourceId::from_source_name("matmul_overflow.mo"), 6, 10);
    let block = ComputeBlock {
        nodes: vec![ComputeNode::MatMul {
            lhs_ops: Vec::new(),
            lhs_start: 0,
            rhs_ops: Vec::new(),
            rhs_start: 0,
            m: usize::MAX,
            k: 1,
            n: 2,
            lhs_pattern: crate::fixture_pattern(1, 1, false),
            rhs_pattern: crate::fixture_pattern(1, 1, false),
            metadata: TensorNodeMetadata::default(),
            span,
        }],
    };

    assert_eq!(
        block.len(),
        Err(SolveProblemShapeContractError::OutputIndexOverflow {
            context: "ComputeBlock::len".to_string(),
            node_index: 0,
            span: Some(span),
        })
    );
}

#[test]
fn compute_block_len_rejects_scalar_cursor_overflow_with_span() {
    let span = Span::from_offsets(SourceId::from_source_name("scalar_overflow.mo"), 3, 8);
    let block = ComputeBlock {
        nodes: vec![
            ComputeNode::MatMul {
                lhs_ops: Vec::new(),
                lhs_start: 0,
                rhs_ops: Vec::new(),
                rhs_start: 0,
                m: usize::MAX,
                k: 1,
                n: 1,
                lhs_pattern: crate::fixture_pattern(1, 1, false),
                rhs_pattern: crate::fixture_pattern(1, 1, false),
                metadata: TensorNodeMetadata::default(),
                span: Span::DUMMY,
            },
            ComputeNode::ScalarPrograms(
                ScalarProgramBlock::with_source_span(
                    vec![vec![
                        LinearOp::Const { dst: 0, value: 0.0 },
                        LinearOp::StoreOutput { src: 0 },
                    ]],
                    provenance(span),
                )
                .expect("scalar fixture is computable"),
            ),
        ],
    };

    assert_eq!(
        block.len(),
        Err(SolveProblemShapeContractError::OutputIndexOverflow {
            context: "ComputeBlock::len".to_string(),
            node_index: 1,
            span: Some(span),
        })
    );
}

#[test]
fn dense_output_map_rejects_stride_overflow() {
    let err = TensorOutputMap::dense_contiguous(0, &wide_2d_domain())
        .expect_err("dense output strides should reject host index overflow");

    assert_eq!(err, TensorOutputMapError::OutputIndexOverflow);
}

#[test]
fn compute_block_len_rejects_output_map_start_overflow_with_span() {
    let span = Span::from_offsets(SourceId::from_source_name("map_overflow.mo"), 10, 14);
    let block = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            domain: StructuredIndexDomain {
                binders: Vec::new(),
            },
            output_map: TensorOutputMap {
                start: usize::MAX,
                strides: Vec::new(),
            },
            base_ops: vec![LinearOp::StoreOutput { src: 0 }],
            load_strides: Vec::new(),
            const_strides: Vec::new(),
            metadata: TensorNodeMetadata::default(),
            span,
        }],
    };

    assert_eq!(
        block.len(),
        Err(SolveProblemShapeContractError::OutputIndexOverflow {
            context: "ComputeBlock::len".to_string(),
            node_index: 0,
            span: Some(span),
        })
    );
}

#[test]
fn compute_block_is_not_empty_for_rank_zero_tensor_domain() {
    let domain = StructuredIndexDomain {
        binders: Vec::new(),
    };
    let block = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            output_map: TensorOutputMap::dense_contiguous(0, &domain)
                .expect("valid dense output map"),
            domain,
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

    assert!(!block.is_empty());
    assert_eq!(block.len(), Ok(1));
}

#[test]
fn compute_node_counts_cover_blocks_and_problem() {
    let scalar = ComputeNode::ScalarPrograms(
        ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            provenance(fixture_span()),
        )
        .expect("scalar fixture is computable"),
    );
    let matmul = tensor_node(1);
    let linsolve = linsolve_node();
    let map = map_node();
    let stencil = stencil_node();
    let block = ComputeBlock {
        nodes: vec![
            scalar,
            matmul.clone(),
            linsolve.clone(),
            map.clone(),
            stencil.clone(),
        ],
    };

    let counts = block.compute_node_counts();
    assert_eq!(counts.scalar_programs, 1);
    assert_eq!(counts.matmul, 1);
    assert_eq!(counts.linsolve, 1);
    assert_eq!(counts.map, 1);
    assert_eq!(counts.affine_stencil, 1);
    assert_eq!(block.tensor_node_count(), 4);

    let mut problem = SolveProblem::default();
    problem.continuous.implicit_rhs = block;
    problem.continuous.derivative_rhs = ComputeBlock {
        nodes: vec![matmul, linsolve, map, stencil],
    };
    let problem_counts = problem.compute_node_counts();
    assert_eq!(problem_counts.scalar_programs, 1);
    assert_eq!(problem_counts.matmul, 2);
    assert_eq!(problem_counts.linsolve, 2);
    assert_eq!(problem_counts.map, 2);
    assert_eq!(problem_counts.affine_stencil, 2);
    assert_eq!(problem_counts.tensor_nodes(), 8);
}

#[test]
fn linear_solve_component_query_covers_scalar_programs_and_nodes() {
    let scalar_linsolve = ScalarProgramBlock::with_source_span(
        vec![vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::Const { dst: 1, value: 2.0 },
            LinearOp::LinearSolveComponent {
                dst: 1,
                matrix_start: 0,
                rhs_start: 1,
                n: 1,
                component: 0,
            },
            LinearOp::StoreOutput { src: 1 },
        ]],
        provenance(fixture_span()),
    )
    .expect("scalar linear-solve fixture is computable");
    assert!(scalar_linsolve.uses_linear_solve_component());

    let scalar_block = ComputeBlock {
        nodes: vec![ComputeNode::ScalarPrograms(scalar_linsolve)],
    };
    assert!(scalar_block.uses_linear_solve_component());

    let tensor_block = ComputeBlock {
        nodes: vec![linsolve_node()],
    };
    assert!(tensor_block.uses_linear_solve_component());

    let mut problem = SolveProblem::default();
    problem.continuous.derivative_rhs = scalar_block;
    assert!(problem.uses_linear_solve_component());
}

fn one_state_derivative() -> ComputeBlock {
    ComputeBlock::from_scalar_program_block(
        ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            provenance(fixture_span()),
        )
        .expect("fixture program is computable"),
    )
}

fn named_y_layout(names: &[&str], y_scalars: usize) -> crate::VarLayout {
    crate::VarLayout::from_parts(
        names
            .iter()
            .enumerate()
            .map(|(index, name)| (name.to_string(), crate::scalar_slot_y(index)))
            .collect(),
        y_scalars,
        0,
    )
}

#[test]
fn derivative_problem_names_its_states_as_solver_coordinates() {
    let problem =
        SolveProblem::with_derivative_rhs(one_state_derivative(), named_y_layout(&["x"], 1))
            .expect("one named state slot per derivative row");
    assert_eq!(problem.solve_layout.state_scalar_count, 1);
    assert_eq!(problem.solve_layout.solver_scalar_count(), 1);
    assert_eq!(
        problem
            .solver_named_report(0..problem.solver_scalar_count())
            .unwrap(),
        vec!["x".to_string()]
    );
}

#[test]
fn derivative_problem_refuses_state_storage_it_cannot_name() {
    for layout in [
        named_y_layout(&[], 1),
        named_y_layout(&["x", "z"], 2),
        named_y_layout(&[], 0),
    ] {
        assert!(matches!(
            SolveProblem::with_derivative_rhs(one_state_derivative(), layout),
            Err(SolveProblemShapeContractError::DerivativeStateStorage { .. })
        ));
    }
}

fn grid_domain(rows: (i64, i64), columns: (i64, i64)) -> StructuredIndexDomain {
    let binder = |id: usize, name: &str, (lower, upper): (i64, i64)| StructuredIndexBinder {
        provenance: rumoca_core::IndexBinderProvenance::Generated,
        id,
        display_name: name.to_string(),
        lower,
        upper,
        step: 1,
    };
    StructuredIndexDomain {
        binders: vec![binder(0, "i", rows), binder(1, "j", columns)],
    }
}

#[test]
fn output_map_from_strided_grid_interior_is_affine() {
    // The interior 2:4 x 2:4 of a 5x5 row-major array starting at slot 25.
    let domain = grid_domain((2, 4), (2, 4));
    let outputs = (2..=4)
        .flat_map(|i| (2..=4).map(move |j| 25 + (i - 1) * 5 + (j - 1)))
        .collect::<Vec<usize>>();
    let map = TensorOutputMap::from_outputs(&domain, &outputs)
        .expect("small grid fits")
        .expect("a grid interior is an affine image of its domain");
    assert_eq!(map.start, 31);
    assert_eq!(
        map.strides,
        vec![
            AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 5,
            },
            AffineStencilIndexStrideTerm {
                dimension: 1,
                stride: 1,
            },
        ]
    );
    assert_eq!(
        map.output_indices(&domain).expect("map enumerates"),
        outputs
    );
}

#[test]
fn output_map_from_non_affine_outputs_is_refused() {
    let domain = grid_domain((1, 2), (1, 2));
    // The fourth point breaks the affine relation of the first three.
    let outputs = [0, 1, 10, 12];
    assert_eq!(
        TensorOutputMap::from_outputs(&domain, &outputs).expect("small grid fits"),
        None
    );
    // A count that differs from the domain size has no map either.
    assert_eq!(
        TensorOutputMap::from_outputs(&domain, &outputs[..3]).expect("small grid fits"),
        None
    );
}

#[test]
fn derivative_exact_cover_rejects_holes_overlap_and_wire_mutation() {
    let missing = ComputeBlock {
        nodes: vec![scalar_node(vec![1])],
    };
    assert!(SolveProblem::with_derivative_rhs(missing, named_y_layout(&["x", "z"], 2)).is_err());
    let overlapping = ComputeBlock {
        nodes: vec![
            scalar_node(vec![0]),
            scalar_node(vec![0]),
            scalar_node(vec![1]),
        ],
    };
    assert!(
        SolveProblem::with_derivative_rhs(overlapping, named_y_layout(&["x", "z"], 2)).is_err()
    );
    let good = ComputeBlock {
        nodes: vec![scalar_node(vec![0]), scalar_node(vec![1])],
    };
    let problem = SolveProblem::with_derivative_rhs(good, named_y_layout(&["x", "z"], 2)).unwrap();
    let mut wire = serde_json::to_value(problem).unwrap();
    wire["continuous"]["derivative_rhs"]["nodes"]
        .as_array_mut()
        .unwrap()
        .remove(0);
    assert!(serde_json::from_value::<SolveProblem>(wire).is_err());
}

#[test]
fn checked_complexity_dense_affine_cover_is_one_run_even_for_huge_domain() {
    let domain = test_domain(100_000_000);
    let block = ComputeBlock {
        nodes: vec![ComputeNode::Map {
            output_map: TensorOutputMap::dense_contiguous(0, &domain).unwrap(),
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
        .validate_exact_output_cover("dense affine cover", 100_000_000)
        .unwrap();
    assert!(
        block
            .validate_exact_output_cover("dense affine cover", 100_000_001)
            .is_err()
    );
}

#[test]
fn extreme_checked_compact_domain_has_correct_tensor_output_indices() {
    let mut domain = test_domain(3);
    domain.binders[0].lower = i64::MIN;
    domain.binders[0].upper = i64::MAX;
    domain.binders[0].step = i64::MAX;
    let map = TensorOutputMap::dense_contiguous(0, &domain).unwrap();
    assert_eq!(map.output_indices(&domain).unwrap(), vec![0, 1, 2]);
}

#[test]
fn checked_tensor_wire_rejects_forged_matrix_pattern() {
    use crate::{PatternDerivation, PatternProvenance, StructuralPattern};
    let span = fixture_span();
    let provenance = PatternProvenance::derived(PatternDerivation::ConservativeFull, span).unwrap();
    let node = ComputeNode::LinSolve {
        setup_ops: [2., 1., 1., 2., 3., 3.]
            .into_iter()
            .enumerate()
            .map(|(dst, value)| LinearOp::Const {
                dst: dst as u32,
                value,
            })
            .collect(),
        matrix_start: 0,
        rhs_start: 4,
        n: 2,
        next_reg: 6,
        matrix_pattern: StructuralPattern::full(2, 2, provenance).unwrap(),
        metadata: TensorNodeMetadata::default(),
        span,
    };
    let block = ComputeBlock { nodes: vec![node] };
    let mut wire = serde_json::to_value(&block).unwrap();
    let node_wire = &mut wire["nodes"][0]["LinSolve"];
    assert!(node_wire.get("matrix_pattern").is_none());
    // Even a well-formed local diagonal claim is not a construction input.
    node_wire["matrix_pattern"] = serde_json::json!({"rows":2,"columns":2,"representation":"diagonal","provenance":{"derivation":"tensor_operand","span":span}});
    assert!(serde_json::from_value::<ComputeBlock>(wire).is_err());
}

#[test]
fn function_conditional_owner_wire_is_nonzero_and_canonical() {
    use crate::FunctionConditionalOwnerId;
    let id = FunctionConditionalOwnerId::checked(9_007_199_254_740_993).unwrap();
    assert_eq!(serde_json::to_string(&id).unwrap(), "\"9007199254740993\"");
    assert_eq!(
        serde_json::from_str::<FunctionConditionalOwnerId>("\"9007199254740993\"").unwrap(),
        id
    );
    for bad in ["0", "\"0\"", "1", "\"01\"", "\"18446744073709551616\""] {
        assert!(
            serde_json::from_str::<FunctionConditionalOwnerId>(bad).is_err(),
            "{bad}"
        );
    }
}

#[test]
fn matrix_wire_derives_exact_zero_evidence_from_its_own_program() {
    use crate::{PatternDerivation, PatternProvenance, StructuralPattern, StructuralPatternView};
    let span = fixture_span();
    let proof = PatternProvenance::derived(PatternDerivation::ConservativeFull, span).unwrap();
    let setup = [2., 0., 0., 2., 3., 3.]
        .into_iter()
        .enumerate()
        .map(|(dst, value)| LinearOp::Const {
            dst: dst as u32,
            value,
        })
        .collect::<Vec<_>>();
    let make = |setup_ops| ComputeBlock {
        nodes: vec![ComputeNode::LinSolve {
            setup_ops,
            matrix_start: 0,
            rhs_start: 4,
            n: 2,
            next_reg: 6,
            matrix_pattern: StructuralPattern::full(2, 2, proof).unwrap(),
            metadata: TensorNodeMetadata::default(),
            span,
        }],
    };
    let block = make(setup.clone());
    let wire = serde_json::to_value(&block).unwrap();
    assert!(wire["nodes"][0]["LinSolve"].get("matrix_pattern").is_none());
    let replay: ComputeBlock = serde_json::from_value(wire).unwrap();
    let [ComputeNode::LinSolve { matrix_pattern, .. }] = replay.nodes.as_slice() else {
        panic!("expected LinSolve")
    };
    assert!(matches!(
        matrix_pattern.view(),
        StructuralPatternView::Diagonal
    ));
    assert!(!matrix_pattern.contains(0, 1));
    // A later nonconstant write invalidates the zero version of register 1.
    let mut changed = setup;
    changed.push(LinearOp::LoadY { dst: 1, index: 0 });
    let replay: ComputeBlock =
        serde_json::from_value(serde_json::to_value(make(changed)).unwrap()).unwrap();
    let [ComputeNode::LinSolve { matrix_pattern, .. }] = replay.nodes.as_slice() else {
        panic!("expected LinSolve")
    };
    assert!(matrix_pattern.contains(0, 1));
    assert!(matches!(matrix_pattern.view(), StructuralPatternView::Full));
}

#[test]
fn matrix_pattern_never_omits_nonzero_after_register_version_changes() {
    use crate::{StructuralPattern, TensorInputKind};
    let base = (0..4)
        .map(|dst| LinearOp::Const { dst, value: 0.0 })
        .collect::<Vec<_>>();
    let possible = [
        LinearOp::Const { dst: 0, value: 1.0 },
        LinearOp::Const { dst: 1, value: 0.0 },
        LinearOp::Move { dst: 2, src: 0 },
        LinearOp::LoadY { dst: 1, index: 0 },
        LinearOp::TensorLoad {
            dst_start: 0,
            input: TensorInputKind::Y,
            input_start: 0,
            count: 2,
            seed_start: None,
            lanes: 1,
        },
    ];
    for first in &possible {
        for second in &possible {
            let ops = base
                .iter()
                .cloned()
                .chain([first.clone(), second.clone()])
                .collect::<Vec<_>>();
            let pattern =
                StructuralPattern::derive_matrix_operand(2, 2, 0, ops.iter(), fixture_span())
                    .unwrap();
            for y in [[-2.0, 3.0], [0., 0.], [1., -1.]] {
                // Tiny independent register execution of the admitted fixture
                // grammar: no structural dependency implementation is reused.
                let mut regs = [0.; 4];
                for op in &ops {
                    match *op {
                        LinearOp::Const { dst, value } => regs[dst as usize] = value,
                        LinearOp::Move { dst, src } => regs[dst as usize] = regs[src as usize],
                        LinearOp::LoadY { dst, index } => regs[dst as usize] = y[index],
                        LinearOp::TensorLoad {
                            dst_start,
                            count,
                            input_start,
                            ..
                        } => regs[dst_start as usize..dst_start as usize + count]
                            .copy_from_slice(&y[input_start..input_start + count]),
                        _ => unreachable!(),
                    }
                }
                for (index, value) in regs.into_iter().enumerate() {
                    assert!(
                        pattern.contains((index / 2) as u32, (index % 2) as u32) || value == 0.0,
                        "omitted nonzero {value} at {index}; {ops:?}"
                    );
                }
            }
        }
    }
}
