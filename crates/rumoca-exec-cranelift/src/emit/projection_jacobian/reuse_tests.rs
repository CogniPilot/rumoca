use super::*;
use crate::emit::host_runtime::take_sin_calls;
use rumoca_ir_solve::{
    AlgebraicProjectionBlock, AlgebraicProjectionPlan, BinaryOp, ContinuousStructuralArtifacts,
    PatternDerivation, PatternProvenance, ScalarProgramBlock, StructuralPattern, UnaryOp,
};

fn application(source: &ScalarProgramBlock) -> ProjectionJacobianApplication {
    block_application(source, vec![0, 1])
}

fn block_application(
    source: &ScalarProgramBlock,
    indices: Vec<usize>,
) -> ProjectionJacobianApplication {
    let span =
        rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name("reuse.mo"), 0, 1);
    let provenance =
        PatternProvenance::derived(PatternDerivation::DependencyPropagation, span).unwrap();
    let width = indices.len();
    let rows = vec![(0..width).collect::<Vec<_>>(); width];
    let pattern =
        StructuralPattern::from_row_dependencies(width, width, &rows, provenance).unwrap();
    let plan = AlgebraicProjectionPlan {
        blocks: (vec![AlgebraicProjectionBlock {
            rows: indices.clone(),
            y_indices: indices,
            tearing: None,
            alternate_charts: Vec::new(),
        }])
        .into(),
    };
    let artifacts = ContinuousStructuralArtifacts::derived(
        None,
        vec![pattern],
        vec![false],
        None,
        vec![],
        None,
    )
    .with_algebraic_output_evaluations(&plan, source, source, source);
    artifacts.algebraic_projection()[0]
        .jacobian_application()
        .unwrap()
        .clone()
}

#[test]
fn scalar_blocks_share_the_source_entry_across_seeds_and_batch_boundaries() {
    use LinearOp as L;
    let row = vec![
        L::LoadSeed { dst: 0, index: 0 },
        L::LoadSeed { dst: 1, index: 1 },
        L::LoadP { dst: 2, index: 0 },
        L::Binary {
            dst: 3,
            op: BinaryOp::Mul,
            lhs: 2,
            rhs: 1,
        },
        L::Binary {
            dst: 4,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        L::Binary {
            dst: 5,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 3,
        },
        L::StoreOutputRange {
            start: 4,
            count: 2,
            stride: 1,
        },
    ];
    let span =
        rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name("reuse.mo"), 0, 1);
    let source =
        ScalarProgramBlock::with_output_indices(vec![row], vec![span], vec![0, 1]).unwrap();
    let compiled = crate::compile_jacobian_scalar_program_block(&source).unwrap();
    let first = block_application(&source, vec![0]);
    let second = block_application(&source, vec![1]);
    let both = application(&source);
    let blocks = compiled
        .prepare_projections(&[&second, &both, &first])
        .unwrap();
    drop(compiled);
    assert!(matches!(
        blocks[0].kernel,
        ProjectionKernel::Selected { .. }
    ));
    assert!(matches!(blocks[1].kernel, ProjectionKernel::Batch(_)));
    assert!(matches!(
        blocks[2].kernel,
        ProjectionKernel::Selected { .. }
    ));
    let y = [1.0, 2.0];
    let mut entry = [99.0];
    {
        let _lease = blocks[0].jit.output_scratch.borrow_mut();
        assert!(blocks[0].call(&y, &[3.0], 0.0, &[], &mut entry).is_err());
        assert_eq!(entry, [99.0]);
    }
    assert!(blocks[0].call(&y, &[], 0.0, &[], &mut entry).is_err());
    assert_eq!(entry, [99.0]);
    for parameter in [3.0, -4.0] {
        blocks[2]
            .call(&y, &[parameter], 0.0, &[], &mut entry)
            .unwrap();
        assert_eq!(entry, [1.0]);
        let mut matrix = [0.0; 4];
        blocks[1]
            .call(&y, &[parameter], 0.0, &[], &mut matrix)
            .unwrap();
        assert_eq!(matrix, [1.0, 1.0, 1.0, parameter]);
        blocks[0]
            .call(&y, &[parameter], 0.0, &[], &mut entry)
            .unwrap();
        assert_eq!(entry, [parameter]);
    }
}

#[test]
fn projection_reuses_primal_work_only_within_one_call() {
    use LinearOp as L;
    let row = vec![
        L::LoadY { dst: 0, index: 0 },
        L::LoadP { dst: 1, index: 0 },
        L::LoadTime { dst: 2 },
        L::Binary {
            dst: 0,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        L::Binary {
            dst: 0,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 2,
        },
        L::Unary {
            dst: 3,
            op: UnaryOp::Sin,
            arg: 0,
        },
        L::LoadSeed { dst: 0, index: 0 },
        L::Binary {
            dst: 4,
            op: BinaryOp::Mul,
            lhs: 3,
            rhs: 0,
        },
        L::LoadSeed { dst: 0, index: 1 },
        L::Binary {
            dst: 5,
            op: BinaryOp::Mul,
            lhs: 3,
            rhs: 0,
        },
        L::StoreOutputRange {
            start: 4,
            count: 2,
            stride: 1,
        },
    ];
    let span =
        rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name("reuse.mo"), 0, 1);
    let source =
        ScalarProgramBlock::with_output_indices(vec![row], vec![span], vec![0, 1]).unwrap();
    let compiled = crate::compile_jacobian_scalar_program_block(&source).unwrap();
    let mut prepared = compiled.prepare_projection(&application(&source)).unwrap();
    // The analytic expected matrix below is the oracle for this work-count
    // regression; do not also count the test-only reference native row calls.
    prepared.validate = false;
    for (y, p, t) in [(0.2_f64, 0.4, 0.5), (1.2, -0.8, 0.1)] {
        take_sin_calls();
        let mut out = [99.0; 4];
        prepared.call(&[y, 7.0], &[p], t, &[], &mut out).unwrap();
        let value = ((y + p) + t).sin();
        assert_eq!(
            out.map(f64::to_bits),
            [value, 0.0, 0.0, value].map(f64::to_bits)
        );
        assert_eq!(
            take_sin_calls(),
            1,
            "seed-independent sine must execute once per call"
        );
    }
}

#[test]
fn projection_keeps_mixed_tensor_seed_lanes_live() {
    use LinearOp as L;
    let row = vec![
        L::TensorLoad {
            dst_start: 0,
            input: rumoca_ir_solve::TensorInputKind::Y,
            input_start: 0,
            count: 2,
            seed_start: Some(0),
            lanes: 2,
        },
        L::TensorTranspose {
            dst_start: 4,
            src_start: 0,
            rows: 1,
            columns: 2,
            element_width: 1,
            lanes: 2,
        },
        L::StoreOutputRange {
            start: 5,
            count: 2,
            stride: 2,
        },
    ];
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("reuse_tensor.mo"),
        0,
        1,
    );
    let source =
        ScalarProgramBlock::with_output_indices(vec![row], vec![span], vec![0, 1]).unwrap();
    let compiled = crate::compile_jacobian_scalar_program_block(&source).unwrap();
    let prepared = compiled.prepare_projection(&application(&source)).unwrap();
    let mut out = [99.0; 4];
    prepared.call(&[2.0, 7.0], &[], 0.0, &[], &mut out).unwrap();
    assert_eq!(out, [1.0, 0.0, 0.0, 1.0]);
}

/// A function conditional that is selected by a primal capture and loads seed
/// `seed` in its selected region, writing register `dst`.
fn seed_reading_conditional(dst: u32, capture: u32, seed: usize) -> LinearOp {
    let condition = vec![
        LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let selected = vec![
        LinearOp::LoadSeed {
            dst: 0,
            index: seed,
        },
        LinearOp::StoreOutput { src: 0 },
    ];
    let fallback = vec![
        LinearOp::Const { dst: 0, value: 0.0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let program = rumoca_ir_solve::FunctionConditionalProgram::checked(
        1,
        [1],
        [(condition, selected)],
        fallback,
    )
    .unwrap();
    LinearOp::FunctionConditional {
        dst_start: dst,
        capture_start: capture,
        program: std::sync::Arc::new(program),
    }
}

/// A conditional whose region loads a seed takes a different value in every
/// color even though everything it reads from registers is primal, so a
/// colored projection evaluates it again for each color instead of reusing the
/// first color's value.
#[test]
fn projection_recomputes_a_conditional_that_loads_a_seed_in_every_color() {
    use LinearOp as L;
    let row = vec![
        L::LoadY { dst: 0, index: 0 },
        seed_reading_conditional(1, 0, 0),
        seed_reading_conditional(2, 0, 1),
        L::StoreOutputRange {
            start: 1,
            count: 2,
            stride: 1,
        },
    ];
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("reuse_conditional.mo"),
        0,
        1,
    );
    let source =
        ScalarProgramBlock::with_output_indices(vec![row], vec![span], vec![0, 1]).unwrap();
    let compiled = crate::compile_jacobian_scalar_program_block(&source).unwrap();
    let mut prepared = compiled.prepare_projection(&application(&source)).unwrap();
    // Compare against the analytic matrix, not the per-row reference check.
    prepared.validate = false;
    let mut out = [99.0; 4];
    prepared.call(&[2.0, 7.0], &[], 0.0, &[], &mut out).unwrap();
    assert_eq!(out, [1.0, 0.0, 0.0, 1.0], "column-major identity");
}

fn reciprocal_owner(span: rumoca_core::Span) -> rumoca_ir_solve::SolvePureCallTable {
    use rumoca_ir_solve as solve;
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let element = solve::SolveScalarType::real(arithmetic);
    let matrix = solve::SolveValueType::tensor(element, vec![1, 1]).unwrap();
    let vector = solve::SolveValueType::tensor(element, vec![1]).unwrap();
    solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![matrix, vector.clone()],
            vec![solve::SolvePureCallOutput::result(vector)],
            span,
            |builder, inputs, outputs| {
                let matrix = builder.load(inputs[0], span)?;
                let rhs = builder.load(inputs[1], span)?;
                let solution = builder.linear_solve(matrix, rhs, span)?;
                builder.store(outputs[0], solution, span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn projection_reuse_preserves_native_failure_and_fresh_parameters() {
    use LinearOp as L;
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("reuse_failure.mo"),
        0,
        1,
    );
    let table = reciprocal_owner(span);
    let row = vec![
        L::LoadY { dst: 0, index: 0 },
        L::Unary {
            dst: 1,
            op: UnaryOp::Sin,
            arg: 0,
        },
        L::LoadP { dst: 2, index: 0 },
        L::Const { dst: 3, value: 1.0 },
        L::PureCall {
            dst_start: 4,
            input_starts: vec![2, 3].into_boxed_slice(),
            site: table.owners()[0].call_site(),
        },
        L::Binary {
            dst: 5,
            op: BinaryOp::Mul,
            lhs: 1,
            rhs: 4,
        },
        L::LoadSeed { dst: 6, index: 0 },
        L::LoadSeed { dst: 7, index: 1 },
        L::Binary {
            dst: 8,
            op: BinaryOp::Mul,
            lhs: 5,
            rhs: 6,
        },
        L::Binary {
            dst: 9,
            op: BinaryOp::Mul,
            lhs: 5,
            rhs: 7,
        },
        L::StoreOutputRange {
            start: 8,
            count: 2,
            stride: 1,
        },
    ];
    let source =
        ScalarProgramBlock::with_output_indices(vec![row], vec![span], vec![0, 1]).unwrap();
    let pure_calls = crate::compile_pure_call_table(&table).unwrap();
    let compiled =
        crate::compile_jacobian_scalar_program_block_with_pure_calls(&source, &pure_calls).unwrap();
    let prepared = compiled.prepare_projection(&application(&source)).unwrap();
    let mut out = [99.0; 4];
    take_sin_calls();
    let error = prepared
        .call(&[0.5, 2.0], &[0.0], 1.0, &[], &mut out)
        .unwrap_err();
    assert!(
        error.to_string().contains("linear solve is singular"),
        "{error}"
    );
    assert_eq!(out, [99.0; 4]);
    assert_eq!(
        take_sin_calls(),
        1,
        "the first sine precedes the singular solve"
    );
    for value in [2.0, 4.0] {
        prepared
            .call(&[0.5, 2.0], &[value], 1.0, &[], &mut out)
            .unwrap();
        let coefficient = 0.5_f64.sin() * (1.0 / value);
        assert_eq!(out, [coefficient, 0.0, 0.0, coefficient]);
        assert_eq!(take_sin_calls(), 1);
    }
}

#[test]
fn projection_table_fault_reaches_native_batch_and_preserves_outputs() {
    use LinearOp as L;
    let row = vec![
        L::LoadP { dst: 0, index: 0 },
        L::Const { dst: 1, value: 1.0 },
        L::LoadY { dst: 2, index: 0 },
        L::Unary {
            dst: 3,
            op: UnaryOp::Sin,
            arg: 2,
        },
        L::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Value,
            dst: 4,
            table_id: 0,
            column: 1,
            input: 3,
        },
        L::LoadSeed { dst: 5, index: 0 },
        L::Binary {
            dst: 6,
            op: BinaryOp::Mul,
            lhs: 4,
            rhs: 5,
        },
        L::LoadSeed { dst: 5, index: 1 },
        L::Binary {
            dst: 7,
            op: BinaryOp::Mul,
            lhs: 4,
            rhs: 5,
        },
        L::StoreOutputRange {
            start: 6,
            count: 2,
            stride: 1,
        },
    ];
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("native_projection_table.mo"),
        1,
        2,
    );
    let source = ScalarProgramBlock::with_program_spans(vec![row], vec![span]).unwrap();
    let compiled = crate::compile_jacobian_scalar_program_block(&source).unwrap();
    let prepared = compiled.prepare_projection(&application(&source)).unwrap();
    let tables = [ExternalTableData {
        id: 42,
        data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    take_sin_calls();
    let mut output = [99.0; 4];
    let error = prepared
        .call(&[0.5, 7.0], &[43.0], 0.0, &tables, &mut output)
        .unwrap_err();
    assert!(
        matches!(
            error,
            CompileError::SourceOperation {
                kind: crate::NativeSourceFault::ExternalTable,
                ..
            }
        ),
        "{error}"
    );
    assert_eq!(
        take_sin_calls(),
        1,
        "native projection batch must reach its table fault"
    );
    assert_eq!(output, [99.0; 4]);
    for _ in 0..2 {
        prepared
            .call(&[0.5, 7.0], &[42.0], 0.0, &tables, &mut output)
            .unwrap();
        let value = 10.0 + 2.0 * 0.5_f64.sin();
        for (actual, expected) in output.into_iter().zip([value, 0.0, 0.0, value]) {
            assert!((actual - expected).abs() <= 32.0 * f64::EPSILON * expected.abs().max(1.0));
        }
    }
}
