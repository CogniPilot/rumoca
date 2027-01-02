use super::*;

fn tensor_domain(count: usize) -> rumoca_core::StructuredIndexDomain {
    rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: count as i64,
            step: 1,
        }],
    }
}

fn native_family_with_base_ops(base_ops: Vec<solve::LinearOp>) -> RenderNativeAffineFamily {
    let domain = tensor_domain(2);
    let output_map =
        solve::TensorOutputMap::dense_contiguous(0, &domain).expect("valid dense output map");
    RenderNativeAffineFamily {
        span: fixture_span("map"),
        node_kind: solve::AffineTensorNodeKind::Map,
        domain,
        output_offset: 0,
        count: 2,
        output_map,
        base_ops,
        load_strides: Vec::new(),
        const_strides: Vec::new(),
    }
}

pub(super) fn fixture_span(name: &'static str) -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name(name), 5, 13)
}

fn pattern(
    rows: usize,
    columns: usize,
    dependencies: Vec<Vec<usize>>,
    span: rumoca_core::Span,
) -> solve::StructuralPattern {
    let provenance =
        solve::PatternProvenance::derived(solve::PatternDerivation::TensorOperand, span)
            .expect("fixture provenance");
    solve::StructuralPattern::from_row_dependencies(rows, columns, &dependencies, provenance)
        .expect("fixture structural pattern")
}

fn full_pattern(rows: usize, columns: usize, span: rumoca_core::Span) -> solve::StructuralPattern {
    pattern(
        rows,
        columns,
        (0..rows).map(|_| (0..columns).collect()).collect(),
        span,
    )
}

fn one_by_one_matmul_node(lhs: f64, rhs: f64, span: rumoca_core::Span) -> solve::ComputeNode {
    solve::ComputeNode::MatMul {
        lhs_ops: vec![solve::LinearOp::Const { dst: 0, value: lhs }],
        lhs_start: 0,
        rhs_ops: vec![solve::LinearOp::Const { dst: 1, value: rhs }],
        rhs_start: 1,
        m: 1,
        k: 1,
        n: 1,
        lhs_pattern: full_pattern(1, 1, span),
        rhs_pattern: full_pattern(1, 1, span),
        metadata: solve::TensorNodeMetadata::default(),
        span,
    }
}

fn one_by_one_matmul_with_compare(span: rumoca_core::Span) -> solve::ComputeNode {
    solve::ComputeNode::MatMul {
        lhs_ops: vec![
            solve::LinearOp::Const { dst: 0, value: 2.0 },
            solve::LinearOp::Const { dst: 1, value: 1.0 },
            solve::LinearOp::Compare {
                dst: 2,
                op: solve::CompareOp::Gt,
                lhs: 0,
                rhs: 1,
            },
        ],
        lhs_start: 2,
        rhs_ops: vec![solve::LinearOp::Const { dst: 3, value: 3.0 }],
        rhs_start: 3,
        m: 1,
        k: 1,
        n: 1,
        lhs_pattern: full_pattern(1, 1, span),
        rhs_pattern: full_pattern(1, 1, span),
        metadata: solve::TensorNodeMetadata::default(),
        span,
    }
}

fn one_by_one_linsolve_with_compare(span: rumoca_core::Span) -> solve::ComputeNode {
    solve::ComputeNode::LinSolve {
        setup_ops: vec![
            solve::LinearOp::Const { dst: 0, value: 2.0 },
            solve::LinearOp::Const { dst: 1, value: 1.0 },
            solve::LinearOp::Compare {
                dst: 2,
                op: solve::CompareOp::Gt,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::Const { dst: 3, value: 6.0 },
        ],
        matrix_start: 2,
        rhs_start: 3,
        n: 1,
        next_reg: 4,
        matrix_pattern: full_pattern(1, 1, span),
        metadata: solve::TensorNodeMetadata::default(),
        span,
    }
}

pub(super) fn const_store_row(value: f64) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::Const { dst: 0, value },
        solve::LinearOp::StoreOutput { src: 0 },
    ]
}

#[test]
fn template_partition_keeps_native_family_rows_out_of_fallback_programs() {
    let span = fixture_span("compact_map_then_scalar.mo");
    let domain = tensor_domain(3);
    let map = solve::ComputeNode::Map {
        output_map: solve::TensorOutputMap::dense_contiguous(0, &domain)
            .expect("valid dense output map"),
        domain,
        base_ops: const_store_row(2.0),
        load_strides: Vec::new(),
        const_strides: Vec::new(),
        metadata: solve::TensorNodeMetadata::default(),
        span,
    };
    let scalar = solve::ComputeNode::ScalarPrograms(
        solve::ScalarProgramBlock::with_source_span(
            vec![const_store_row(7.0)],
            span.require_provenance("template-partition scalar fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture program is computable"),
    );

    let partition = native_family_template_partition(&solve::ComputeBlock {
        nodes: vec![map, scalar],
    })
    .expect("native family followed by scalar fallback should partition");

    assert_eq!(partition.families.len(), 1);
    assert_eq!(partition.fallback_programs, vec![const_store_row(7.0)]);
    assert_eq!(partition.scalar_fallback_rows.len(), 1);
    assert_eq!(partition.scalar_fallback_rows[0].row_index, 0);
    assert_eq!(partition.scalar_fallback_rows[0].output_index, 3);
}

#[test]
fn template_partition_places_mixed_scalar_and_tensor_outputs() {
    let span = fixture_span("mixed_template_partition.mo");
    let block = solve::ComputeBlock {
        nodes: vec![
            one_by_one_matmul_node(2.0, 3.0, span),
            solve::ComputeNode::ScalarPrograms(
                solve::ScalarProgramBlock::with_output_indices(
                    vec![const_store_row(7.0)],
                    vec![span],
                    vec![3],
                )
                .expect("mixed scalar/tensor fixture metadata should match row count"),
            ),
            one_by_one_matmul_node(5.0, 11.0, span),
        ],
    };

    let partition = native_family_template_partition(&block)
        .expect("valid mixed block should partition for native template context");
    let output_indices = partition
        .scalar_fallback_rows
        .iter()
        .map(|row| row.output_index)
        .collect::<Vec<_>>();
    assert_eq!(output_indices, vec![0, 3, 4]);
}

#[test]
fn template_partition_tracks_multi_output_tensor_fallback_program() {
    let span = fixture_span("multi_output_tensor_template_partition.mo");
    let block = solve::ComputeBlock {
        nodes: vec![solve::ComputeNode::MatMul {
            lhs_ops: vec![solve::LinearOp::Const { dst: 0, value: 2.0 }],
            lhs_start: 0,
            rhs_ops: vec![solve::LinearOp::Const { dst: 1, value: 3.0 }],
            rhs_start: 1,
            m: 2,
            k: 1,
            n: 2,
            lhs_pattern: full_pattern(2, 1, span),
            rhs_pattern: full_pattern(1, 2, span),
            metadata: solve::TensorNodeMetadata::default(),
            span,
        }],
    };

    let partition = native_family_template_partition(&block)
        .expect("valid multi-output tensor fallback should partition");
    let rows = partition
        .scalar_fallback_rows
        .iter()
        .map(|row| (row.row_index, row.output_index, row.output_ordinal))
        .collect::<Vec<_>>();

    assert_eq!(rows, vec![(0, 0, 0), (0, 1, 1), (0, 2, 2), (0, 3, 3)]);
}

#[test]
fn template_partition_retains_fallback_for_unsupported_mlir_dense_ops() {
    let span = fixture_span("matmul_compare_fallback.mo");
    let partition = native_family_template_partition(&solve::ComputeBlock {
        nodes: vec![one_by_one_matmul_with_compare(span)],
    })
    .expect("unsupported native MLIR setup should still scalarize");

    assert!(partition.native_dense_nodes.is_empty());
    assert_eq!(partition.fallback_programs.len(), 1);
    assert_eq!(partition.scalar_fallback_rows.len(), 1);
    assert!(!partition.scalar_fallback_rows[0].native_dense);
}

#[test]
fn template_partition_retains_linsolve_fallback_for_unsupported_mlir_dense_ops() {
    let span = fixture_span("linsolve_compare_fallback.mo");
    let partition = native_family_template_partition(&solve::ComputeBlock {
        nodes: vec![one_by_one_linsolve_with_compare(span)],
    })
    .expect("unsupported native MLIR setup should still scalarize");

    assert!(partition.native_dense_nodes.is_empty());
    assert_eq!(partition.fallback_programs.len(), 1);
    assert_eq!(partition.scalar_fallback_rows.len(), 1);
    assert!(!partition.scalar_fallback_rows[0].native_dense);
}

#[test]
fn template_partition_tracks_multi_output_scalar_program() {
    let span = fixture_span("multi_output_scalar_template_partition.mo");
    let block = solve::ComputeBlock {
        nodes: vec![solve::ComputeNode::ScalarPrograms(
            solve::ScalarProgramBlock::with_output_indices(
                vec![vec![
                    solve::LinearOp::Const { dst: 0, value: 2.0 },
                    solve::LinearOp::Const { dst: 1, value: 3.0 },
                    solve::LinearOp::StoreOutput { src: 0 },
                    solve::LinearOp::StoreOutput { src: 1 },
                ]],
                vec![span],
                vec![3, 4],
            )
            .expect("multi-output scalar fixture metadata should match output count"),
        )],
    };

    let partition = native_family_template_partition(&block)
        .expect("valid multi-output scalar fallback should partition");
    let rows = partition
        .scalar_fallback_rows
        .iter()
        .map(|row| (row.row_index, row.output_index, row.output_ordinal))
        .collect::<Vec<_>>();

    assert_eq!(rows, vec![(0, 3, 0), (0, 4, 1)]);
}

#[test]
fn template_partition_rejects_tensor_fallback_without_source_span() {
    let mut node = one_by_one_matmul_node(2.0, 3.0, fixture_span("unspanned_tensor_fallback.mo"));
    let solve::ComputeNode::MatMul { span, .. } = &mut node else {
        unreachable!("fixture helper constructs a matrix product")
    };
    *span = rumoca_core::Span::DUMMY;
    let block = solve::ComputeBlock { nodes: vec![node] };

    let err = match native_family_template_partition(&block) {
        Ok(_) => panic!("template partitioning should reject unspanned tensor fallback nodes"),
        Err(err) => err,
    };

    assert_eq!(err.source_span(), None);
    assert!(
        err.to_string().contains("missing source span metadata"),
        "error should explain missing source span metadata: {err}"
    );
}

#[test]
fn scalar_program_block_source_queries_preserve_exact_row_spans() {
    let first_span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("render_scalar_source.mo"),
        17,
        29,
    );
    let second_span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("render_scalar_source.mo"),
        30,
        42,
    );
    let block = solve::ScalarProgramBlock::with_program_spans(
        vec![const_store_row(1.0), const_store_row(2.0)],
        vec![first_span, second_span],
    )
    .expect("render scalar span fixture metadata should match row count");

    assert_eq!(
        scalar_program_block_source_span(&block).expect("source span"),
        first_span
    );
    assert_eq!(block.program_span(0), Some(first_span));
    assert_eq!(block.program_span(1), Some(second_span));
}

#[test]
fn wgsl_kernel_schedule_entry_count_rejects_overflow() {
    let err = wgsl_kernel_schedule_entry_count(usize::MAX, 1, 1, false)
        .expect_err("native plus scalar schedule entries should reject host overflow")
        .to_string();

    assert!(err.contains("WGSL kernel schedule entry count overflows host index range"));
}

#[test]
fn scalar_kernel_chunk_count_rejects_zero_workgroup_size() {
    let err = scalar_kernel_chunk_count(1, 0)
        .expect_err("zero workgroup size should be rejected defensively")
        .to_string();

    assert!(err.contains("workgroup_size must be greater than zero"));
}

#[test]
fn wgsl_kernel_workgroup_total_rejects_zero_workgroup_size() {
    let err = wgsl_kernel_workgroup_total(&[], &[], 0)
        .expect_err("zero workgroup size should be rejected defensively")
        .to_string();

    assert!(err.contains("workgroup_size must be greater than zero"));
}

#[test]
fn kernel_workgroup_count_rejects_overflow() {
    let err = kernel_workgroup_count(usize::MAX, 2, "test kernel")
        .expect_err("overflowing workgroup count should fail")
        .to_string();

    assert!(err.contains("test kernel workgroup count overflows host index range"));
}

#[test]
fn structured_binder_value_count_accepts_descending_domain() {
    let binder = rumoca_core::StructuredIndexBinder {
        provenance: rumoca_core::IndexBinderProvenance::Generated,
        id: 0,
        display_name: "i".to_string(),
        lower: 5,
        upper: 1,
        step: -2,
    };

    assert_eq!(binder.value_count_for_render().expect("valid count"), 3);
}

#[test]
fn structured_binder_value_count_rejects_extent_overflow() {
    let binder = rumoca_core::StructuredIndexBinder {
        provenance: rumoca_core::IndexBinderProvenance::Generated,
        id: 0,
        display_name: "i".to_string(),
        lower: i64::MIN,
        upper: i64::MAX,
        step: 1,
    };

    let err = binder
        .value_count_for_render()
        .expect_err("overflowing structured domain extent should fail")
        .to_string();

    assert!(err.contains("structured domain extent overflows"));
}

#[test]
fn structured_binder_value_count_rejects_step_magnitude_overflow() {
    let binder = rumoca_core::StructuredIndexBinder {
        provenance: rumoca_core::IndexBinderProvenance::Generated,
        id: 0,
        display_name: "i".to_string(),
        lower: 1,
        upper: 1,
        step: i64::MIN,
    };

    let err = binder
        .value_count_for_render()
        .expect_err("i64::MIN negative step magnitude should fail")
        .to_string();

    assert!(err.contains("structured domain step magnitude overflows"));
}

#[test]
fn native_family_inventory_rejects_invalid_domain_metadata() {
    let mut family =
        native_family_with_base_ops(vec![solve::LinearOp::Const { dst: 0, value: 1.0 }]);
    family.domain.binders[0].step = 0;
    let native_families = Value::from_object(SolveNativeFamiliesValue::new(vec![family]));

    let err = render_wgsl_native_family_inventory_json_function(native_families)
        .expect_err("invalid native family domain metadata should fail inventory rendering")
        .to_string();

    assert!(err.contains("structured domain step cannot be zero"));
}

#[test]
fn mlir_compact_projection_keeps_large_products_shaped() {
    let span = fixture_span("large_product.mo");
    let provenance =
        solve::PatternProvenance::derived(solve::PatternDerivation::ConservativeFull, span)
            .unwrap();
    let (m, k, n) = (4096, 8192, 1536);
    let load = |dst_start, input, count| {
        vec![solve::LinearOp::TensorLoad {
            dst_start,
            input,
            input_start: 0,
            count,
            lanes: 1,
            seed_start: None,
        }]
    };
    let block = solve::ComputeBlock {
        nodes: vec![solve::ComputeNode::MatMul {
            lhs_start: 0,
            lhs_ops: load(0, solve::TensorInputKind::Y, m * k),
            rhs_start: (m * k) as u32,
            rhs_ops: load((m * k) as u32, solve::TensorInputKind::P, k * n),
            m,
            k,
            n,
            lhs_pattern: solve::StructuralPattern::full(m, k, provenance).unwrap(),
            rhs_pattern: solve::StructuralPattern::full(k, n, provenance).unwrap(),
            metadata: Default::default(),
            span,
        }],
    };
    let derivative = super::super::solve_template_compute_block_json(&block, None).unwrap();
    let plan = derivative.get_attr("mlir_partition").unwrap();
    assert_eq!(
        plan.get_attr("scalar_fallback_rows").unwrap().len(),
        Some(0)
    );
    let mut env = super::super::create_environment();
    let source = crate::templates::builtin_target("mlir")
        .unwrap()
        .template_source("mlir.mlir.jinja")
        .unwrap();
    env.add_template("projection", source).unwrap();
    let mlir = env.get_template("projection").unwrap().render(minijinja::context! {
        solve_blocks => minijinja::context! {continuous => minijinja::context!{derivative_rhs => derivative}},
        model_name => "projection",
        real => minijinja::context! { bits => 64 },
    }).unwrap();
    assert_eq!(mlir.matches("linalg.matmul").count(), 1);
    assert!(mlir.contains("memref<4096x1536xf64>"));
    assert!(
        mlir.len() < 8192,
        "large product emitted {} bytes",
        mlir.len()
    );
}

#[test]
fn matmul_render_shape_rejects_output_count_overflow() {
    let mut node = one_by_one_matmul_node(1., 2., fixture_span("matmul overflow"));
    if let solve::ComputeNode::MatMul { m, n, .. } = &mut node {
        *m = usize::MAX;
        *n = 2;
    }
    let err = node
        .matrix_layout(0)
        .expect_err("MatMul output count should reject host index overflow")
        .to_string();

    assert!(err.contains("matrix output placement overflows host index range"));
}

#[test]
fn linsolve_render_shape_rejects_matrix_count_overflow() {
    let mut node = one_by_one_linsolve_with_compare(fixture_span("linsolve overflow"));
    if let solve::ComputeNode::LinSolve { n, .. } = &mut node {
        *n = usize::MAX;
    }
    let err = node
        .matrix_layout(0)
        .expect_err("LinSolve matrix count should reject host index overflow")
        .to_string();

    assert!(err.contains("LinSolve matrix element count overflows host index range"));
}

#[test]
fn native_family_stride_error_reports_op_kind() {
    let mut family =
        native_family_with_base_ops(vec![solve::LinearOp::Const { dst: 0, value: 1.0 }]);
    family.load_strides = vec![solve::AffineStencilLoadStride {
        op_position: 0,
        terms: vec![solve::AffineStencilIndexStrideTerm {
            dimension: 0,
            stride: 1,
        }],
    }];

    let err = render_native_family_expr_wgsl(
        &family,
        &Value::from_serialize(()),
        &PrintedExtrema::default(),
    )
    .expect_err("non-load stride target should fail rendering")
    .to_string();

    assert!(err.contains("native family stride targets a non-load op: Const"));
    assert!(!err.contains("Const {"));
}

#[test]
fn native_family_const_stride_error_reports_op_kind() {
    let mut family = native_family_with_base_ops(vec![solve::LinearOp::LoadY { dst: 0, index: 0 }]);
    family.const_strides = vec![solve::AffineStencilConstStride {
        op_position: 0,
        terms: vec![solve::AffineStencilConstStrideTerm {
            dimension: 0,
            stride: 1.0,
        }],
    }];

    let err = render_native_family_expr_wgsl(
        &family,
        &Value::from_serialize(()),
        &PrintedExtrema::default(),
    )
    .expect_err("non-const stride target should fail rendering")
    .to_string();

    assert!(err.contains("native family const stride targets a non-const op: LoadY"));
    assert!(!err.contains("LoadY {"));
}

#[test]
fn wgsl_native_family_combines_duplicate_stride_descriptors() {
    let mut family = native_family_with_base_ops(vec![
        solve::LinearOp::LoadY { dst: 0, index: 0 },
        solve::LinearOp::StoreOutput { src: 0 },
    ]);
    family.load_strides = vec![
        solve::AffineStencilLoadStride {
            op_position: 0,
            terms: vec![solve::AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: isize::MAX,
            }],
        },
        solve::AffineStencilLoadStride {
            op_position: 0,
            terms: vec![solve::AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 1,
            }],
        },
        solve::AffineStencilLoadStride {
            op_position: 0,
            terms: vec![solve::AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: -isize::MAX,
            }],
        },
    ];

    let rendered = render_native_family_expr_wgsl(
        &family,
        &Value::from_serialize(()),
        &PrintedExtrema::default(),
    )
    .expect("the combined stride is representable in WGSL");
    assert!(rendered.contains("* 1"), "{rendered}");
    assert!(!rendered.contains(&isize::MAX.to_string()), "{rendered}");
}

#[test]
fn render_solve_row_output_wgsl_selects_store_output_ordinal() {
    let cfg = SolveRowCConfig::from_value(&Value::from_serialize(()));
    let row = Value::from_serialize(vec![
        solve::LinearOp::Const { dst: 0, value: 2.0 },
        solve::LinearOp::Const { dst: 1, value: 3.0 },
        solve::LinearOp::StoreOutput { src: 0 },
        solve::LinearOp::StoreOutput { src: 1 },
    ]);

    let first = render_solve_row_output_for(
        &row,
        0,
        &cfg,
        SolveRowDialect::Wgsl(&PrintedExtrema::default()),
    )
    .expect("first StoreOutput should render");
    let second = render_solve_row_output_for(
        &row,
        1,
        &cfg,
        SolveRowDialect::Wgsl(&PrintedExtrema::default()),
    )
    .expect("second StoreOutput should render");

    assert_ne!(first, second);
    assert!(first.contains("2.0"), "first output should use r0: {first}");
    assert!(
        second.contains("3.0"),
        "second output should use r1: {second}"
    );
}

#[test]
fn native_family_override_error_reports_op_kind() {
    let overrides = std::collections::HashMap::from([(0usize, "42.0".to_string())]);
    let cfg = SolveRowCConfig::from_value(&Value::from_serialize(()));
    let ops = vec![solve::LinearOp::Binary {
        dst: 0,
        op: solve::BinaryOp::Add,
        lhs: 0,
        rhs: 0,
    }];

    let err = render_solve_row_typed_with_overrides(
        &ops,
        &overrides,
        &cfg,
        SolveRowDialect::Wgsl(&PrintedExtrema::default()),
    )
    .expect_err("override on non-load op should fail rendering")
    .to_string();

    assert!(err.contains("native family override targets a non-load/non-const op: Binary"));
    assert!(!err.contains("Binary {"));
}

#[test]
fn unsupported_typed_op_error_reports_op_kind() {
    let cfg = SolveRowCConfig::from_value(&Value::from_serialize(()));
    let ops = vec![solve::LinearOp::TableNextEvent {
        clock: None,
        dst: 0,
        table_id: 0,
        time: 1,
    }];

    let err = render_solve_row_typed_with_overrides(
        &ops,
        &std::collections::HashMap::new(),
        &cfg,
        SolveRowDialect::Wgsl(&PrintedExtrema::default()),
    )
    .expect_err("unsupported typed op should fail rendering")
    .to_string();

    assert!(err.contains("unsupported solve LinearOp: TableNextEvent"));
    assert!(!err.contains("TableNextEvent {"));
}

#[test]
fn typed_slice_update_preserves_base_and_visits_candidates_in_source_order() {
    use solve::{LinearOp, TensorUpdateSubscript};

    let cfg = SolveRowCConfig::from_value(&Value::from_serialize(()));
    let extrema = PrintedExtrema::default();
    let mut regs = ["base_a", "base_b", "first", "second", "i", "j"]
        .map(String::from)
        .to_vec();
    let update = LinearOp::TensorUpdate {
        dst_start: 6,
        base_start: 0,
        value_start: 2,
        dimensions: vec![2].into(),
        subscripts: vec![TensorUpdateSubscript::Slice {
            start: 4,
            dimensions: vec![2].into(),
        }]
        .into(),
        lanes: 1,
    };
    let render = |regs: &mut Vec<String>| {
        render_solve_op_typed(&update, &cfg, SolveRowDialect::Wgsl(&extrema), regs, None)
    };
    assert!(render(&mut regs).expect("slice update").is_none());
    for (slot, base, coordinate) in [(6, "base_a", 1), (7, "base_b", 2)] {
        let guard = |name| format!("select(0.0, 1.0, ({name}) == ({coordinate}.0))");
        let tail = format!("select(({base}), (second), ({}) != 0.0)", guard("j"));
        assert_eq!(
            regs[slot],
            format!("select(({tail}), (first), ({}) != 0.0)", guard("i"))
        );
    }

    regs.truncate(5);
    let err = render(&mut regs).expect_err("a missing second index has no default");
    assert!(err.to_string().contains("unset register 5"), "{err}");
}

#[test]
fn typed_dot_preserves_empty_and_left_associated_sums() {
    let cfg = SolveRowCConfig::from_value(&Value::from_serialize(()));
    let render = |count| {
        let mut regs = ["a", "b", "c", "d", "e", "f"].map(String::from).to_vec();
        let dot = solve::LinearOp::DotProduct {
            dst: 6,
            lhs_start: 0,
            rhs_start: 1,
            count,
            lhs_stride: 2,
            rhs_stride: 2,
        };
        render_solve_op_typed(
            &dot,
            &cfg,
            SolveRowDialect::Wgsl(&PrintedExtrema::default()),
            &mut regs,
            None,
        )?;
        Ok::<_, minijinja::Error>(regs.pop().expect("destination register"))
    };

    assert_eq!(render(0).expect("empty dot"), "0.0");
    assert_eq!(render(1).expect("single term"), "((a) * (b))");
    let first_two = "((((a) * (b))) + (((c) * (d))))";
    assert_eq!(
        render(3).expect("three terms"),
        format!("(({first_two}) + (((e) * (f))))")
    );
    let error = render(4).expect_err("the destination is not an input");
    assert!(error.to_string().contains("unset register 6"), "{error}");
}

#[test]
fn rendered_matrix_products_start_each_output_from_its_first_term() {
    // A 1x2 by 2x1 product renders exactly as the first-term DotProduct over
    // the same registers, with no `0.0` start (which would erase a `-0.0`
    // dot's sign), primal and tangent alike.
    let cfg = SolveRowCConfig::from_value(&Value::from_serialize(()));
    let constants = |values: &[f64]| {
        values
            .iter()
            .enumerate()
            .map(|(dst, value)| solve::LinearOp::Const {
                dst: dst as solve::Reg,
                value: *value,
            })
            .collect::<Vec<_>>()
    };
    let overrides = std::collections::HashMap::new();
    let render = |ops: &[solve::LinearOp]| {
        render_solve_row_typed_with_overrides(
            ops,
            &overrides,
            &cfg,
            SolveRowDialect::Wgsl(&PrintedExtrema::default()),
        )
        .expect("the product renders")
    };
    let mut product = constants(&[2.0, 3.0, 5.0, 7.0]);
    product.extend([
        solve::LinearOp::MatrixMultiply {
            dst_start: 4,
            lhs_start: 0,
            rhs_start: 2,
            rows: 1,
            inner: 2,
            columns: 1,
            lanes: 1,
        },
        solve::LinearOp::StoreOutput { src: 4 },
    ]);
    let mut dot = constants(&[2.0, 3.0, 5.0, 7.0]);
    dot.extend([
        solve::LinearOp::DotProduct {
            dst: 4,
            lhs_start: 0,
            rhs_start: 2,
            count: 2,
            lhs_stride: 1,
            rhs_stride: 1,
        },
        solve::LinearOp::StoreOutput { src: 4 },
    ]);
    let primal = render(&product);
    assert_eq!(primal, render(&dot));
    assert!(!primal.contains("0.0"), "{primal}");
    let mut dual = constants(&[2.0, 3.0, 5.0, 7.0, 11.0, 13.0, 17.0, 19.0]);
    dual.extend([solve::LinearOp::MatrixMultiply {
        dst_start: 8,
        lhs_start: 0,
        rhs_start: 4,
        rows: 1,
        inner: 2,
        columns: 1,
        lanes: 2,
    }]);
    for src in [8, 9] {
        let mut row = dual.clone();
        row.push(solve::LinearOp::StoreOutput { src });
        let rendered = render(&row);
        assert!(!rendered.contains("0.0"), "register {src}: {rendered}");
    }
}

/// An inline WGSL power holds |n| copies of its base, every square doubling
/// the text, so a short plan renders while a plan whose expression outgrows
/// the bound refuses with a diagnostic.
#[test]
fn wgsl_integer_power_refuses_an_expression_past_its_bound() {
    let power = |exponent| solve::IntegerPower::new(exponent).expect("exponent has a product");
    let base = || vec!["y[0]".to_owned(), "s[0]".to_owned()];
    let cube = render_integer_power_element(
        SolveRowDialect::Wgsl(&PrintedExtrema::default()),
        power(3),
        base(),
    )
    .expect("a cube renders");
    assert_eq!(cube.len(), 2);
    assert_eq!(cube[0].matches("y[0]").count(), 3);
    // The `1 / x` of a negative exponent renders the `TensorBinary` quotient
    // of `.^ -1`, its numerator the constant 1 with a zero tangent.
    let one = vec!["1.0".to_owned(), "0.0".to_owned()];
    let quotient = render_tensor_binary_element(
        SolveRowDialect::Wgsl(&PrintedExtrema::default()),
        solve::BinaryOp::Div,
        &one,
        &base(),
    )
    .expect("a quotient renders");
    let inverse_square = render_integer_power_element(
        SolveRowDialect::Wgsl(&PrintedExtrema::default()),
        power(-2),
        base(),
    )
    .expect("an inverse square renders");
    let squared = render_tensor_binary_element(
        SolveRowDialect::Wgsl(&PrintedExtrema::default()),
        solve::BinaryOp::Mul,
        &quotient,
        &quotient,
    )
    .expect("a square renders");
    assert_eq!(inverse_square, squared);
    for exponent in [1 << 40, i64::MAX, i64::MIN] {
        let error = render_integer_power_element(
            SolveRowDialect::Wgsl(&PrintedExtrema::default()),
            power(exponent),
            base(),
        )
        .expect_err("a plan past the bound refuses");
        assert!(
            error.to_string().contains("WGSL row expression"),
            "{exponent}: {error}"
        );
    }
}

/// The MLIR template prints the issued row type; a render context without
/// `real` is refused by name before anything is printed.
#[test]
fn mlir_template_refuses_a_context_without_the_issued_row_type() {
    let mut env = super::super::create_environment();
    let source = crate::templates::builtin_target("mlir")
        .unwrap()
        .template_source("mlir.mlir.jinja")
        .unwrap();
    env.add_template("projection", source).unwrap();
    let error = env
        .get_template("projection")
        .unwrap()
        .render(minijinja::context! { model_name => "projection" })
        .expect_err("a context without real is refused");
    assert!(
        error.to_string().contains("render context lacks real"),
        "{error}"
    );
}

#[test]
fn mlir_dense_layout_requires_a_typed_node_and_its_placement() {
    let fields = minijinja::context! { m => 1, k => 1, n => 1, lhs_start => 0, rhs_start => 1 };
    let error = solve_matmul_plan(fields, 64).expect_err("unbound shape");
    assert!(error.to_string().contains("typed dense Solve node"));
    let node = one_by_one_matmul_node(1., 2., fixture_span("placement"));
    assert_eq!(node.matrix_layout(9).unwrap().output(), 9..10);
    assert!(node.matrix_layout(usize::MAX).is_err());
}

#[cfg(target_pointer_width = "64")]
#[test]
fn mlir_affine_target_refines_the_issued_host_bound() {
    let plan = |index| {
        let family = native_family_with_base_ops(vec![solve::LinearOp::LoadY { dst: 0, index }]);
        let families = Value::from_object(SolveNativeFamiliesValue::new(vec![family]));
        solve_affine_loop(families.get_item(&Value::from(0)).unwrap())
    };
    assert!(plan(i64::MAX as usize).is_ok());
    let error = plan(i64::MAX as usize + 1).expect_err("target width");
    assert!(error.to_string().contains("exceeds MLIR i64 index range"));
}
