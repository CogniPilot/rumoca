use super::*;
use std::cell::Cell;

struct RefusingTargetBackend;

impl SolveExecutionBackend for RefusingTargetBackend {
    fn compile_expression(
        &self,
        _: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        Err("private target tuple is unsupported".into())
    }
}

#[test]
fn issued_target_query_refusal_is_reported_during_preparation_with_its_source() {
    let block = spanned_block(
        vec![shifted_variable_residual_row(0, 1.0)],
        "unsupported_target.mo",
    );
    let span = block.program_span(0).unwrap();
    let source = PreparedScalarProgramBlock::new(block).unwrap();
    let backend = super::super::test_kernels::recording::RecordingBackend::new(Rc::new(
        RefusingTargetBackend,
    ));
    let error = super::super::compiled_targets::TargetQueries::prepare(
        &source,
        [(0, 0)],
        &backend,
        RowEvalContext::default(),
    )
    .err()
    .expect("required query code must exist before a runnable query is issued");
    assert!(matches!(
        error,
        EvalSolveError::CompiledExecution { span: Some(owner), .. } if owner == span
    ));
    assert_eq!(
        backend.requests(),
        (0, 0, 0),
        "target preparation must not request unrelated products"
    );
}

#[test]
fn eager_target_query_preserves_tiny_values_without_mutating_solver_state() {
    let source = PreparedScalarProgramBlock::new(spanned_block(
        vec![shifted_variable_residual_row(0, 1e-17)],
        "tiny_eager_target.mo",
    ))
    .unwrap();
    let backend = super::super::test_kernels::ReferenceBackend;
    let queries = super::super::compiled_targets::TargetQueries::prepare(
        &source,
        [(0, 0)],
        &backend,
        RowEvalContext::default(),
    )
    .unwrap();
    let y = [1e20];
    assert_eq!(
        queries
            .call((0, 0, 0), (&y, &[], 0.0), RowEvalContext::default())
            .unwrap(),
        Some(1e-17)
    );
    assert_eq!(y, [1e20]);
    assert_eq!(
        queries
            .call((0, 0, 1), (&y, &[], 0.0), RowEvalContext::default())
            .unwrap(),
        None
    );
}

#[test]
fn invalid_issued_target_row_is_a_preparation_error() {
    let source = PreparedScalarProgramBlock::new(spanned_block(
        vec![shifted_variable_residual_row(0, 1.0)],
        "bad_target_row.mo",
    ))
    .unwrap();
    let backend = super::super::test_kernels::ReferenceBackend;
    assert!(matches!(
        super::super::compiled_targets::TargetQueries::prepare(
            &source,
            [(2, 0)],
            &backend,
            RowEvalContext::default()
        ),
        Err(EvalSolveError::InvalidRow { .. })
    ));
}

#[test]
fn eager_affine_target_query_preserves_exact_values_and_singular_coefficients() {
    let source = PreparedScalarProgramBlock::new(spanned_block(
        vec![vec![
            solve::LinearOp::LoadP { dst: 0, index: 0 },
            solve::LinearOp::LoadY { dst: 1, index: 0 },
            solve::LinearOp::Binary {
                dst: 2,
                op: solve::BinaryOp::Mul,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::Const { dst: 3, value: 4.0 },
            solve::LinearOp::Binary {
                dst: 4,
                op: solve::BinaryOp::Sub,
                lhs: 2,
                rhs: 3,
            },
            solve::LinearOp::StoreOutput { src: 4 },
        ]],
        "affine_eager_target.mo",
    ))
    .unwrap();
    let backend = super::super::test_kernels::ReferenceBackend;
    let queries = super::super::compiled_targets::TargetQueries::prepare(
        &source,
        [(0, 0)],
        &backend,
        RowEvalContext::default(),
    )
    .unwrap();
    for coefficient in [2.0, -4.0, 1e-20] {
        let y = [1e30];
        assert_eq!(
            queries
                .call(
                    (0, 0, 0),
                    (&y, &[coefficient], 0.0),
                    RowEvalContext::default()
                )
                .unwrap(),
            Some(4.0 / coefficient)
        );
        assert_eq!(y, [1e30]);
    }
    for coefficient in [0.0, f64::INFINITY, f64::NAN] {
        assert!(matches!(
            queries.call(
                (0, 0, 0),
                (&[1.0], &[coefficient], 0.0),
                RowEvalContext::default()
            ),
            Err(RuntimeSolveError::RefreshTargetSingular {
                row: 0,
                target_y_index: 0,
                span: Some(_),
                ..
            })
        ));
    }
}

#[test]
fn a_shared_target_family_checks_only_the_selected_coefficient() {
    let load = |dst_start, input| solve::LinearOp::TensorLoad {
        dst_start,
        input,
        input_start: 0,
        count: 2,
        seed_start: None,
        lanes: 1,
    };
    let source = PreparedScalarProgramBlock::new(spanned_block(
        vec![vec![
            load(0, solve::TensorInputKind::Y),
            load(2, solve::TensorInputKind::P),
            solve::LinearOp::TensorBinary {
                dst_start: 4,
                op: solve::BinaryOp::Mul,
                lhs_start: 0,
                rhs_start: 2,
                count: 2,
                lhs_stride: 1,
                rhs_stride: 1,
                lanes: 1,
            },
            solve::LinearOp::Const { dst: 6, value: 4.0 },
            solve::LinearOp::TensorBinary {
                dst_start: 7,
                op: solve::BinaryOp::Sub,
                lhs_start: 4,
                rhs_start: 6,
                count: 2,
                lhs_stride: 1,
                rhs_stride: 0,
                lanes: 1,
            },
            solve::LinearOp::StoreOutputRange {
                start: 7,
                count: 2,
                stride: 1,
            },
        ]],
        "shared_coefficient_family.mo",
    ))
    .unwrap();
    let first = source.portable_target_value_plan(0, 0, 0).unwrap().unwrap();
    let second = source.portable_target_value_plan(0, 1, 1).unwrap().unwrap();
    assert_eq!(first.canonical_prefix_len(), second.canonical_prefix_len());
    assert_ne!(
        first.private_result_offset(),
        second.private_result_offset()
    );
    let queries = super::super::compiled_targets::TargetQueries::prepare(
        &source,
        [(0, 0), (1, 1)],
        &super::super::test_kernels::ReferenceBackend,
        RowEvalContext::default(),
    )
    .unwrap();
    for coefficient in [0.0, f64::NAN] {
        let y = [1e30, -1e30];
        let inputs = (&y[..], &[2.0, coefficient][..], 0.0);
        assert_eq!(
            queries
                .call((0, 0, 0), inputs, RowEvalContext::default())
                .unwrap(),
            Some(2.0)
        );
        assert!(matches!(
            queries.call((0, 1, 1), inputs, RowEvalContext::default()),
            Err(RuntimeSolveError::RefreshTargetSingular {
                row: 0,
                target_y_index: 1,
                ..
            })
        ));
        assert_eq!(y, [1e30, -1e30]);
    }
}

/// A backend that declares selected programs: a selectable block runs one
/// program alone, each through the reference evaluator, and refuses a
/// whole-block call. It counts both kinds of compile.
#[derive(Default)]
struct SelectingBackend {
    selects: bool,
    declines: bool,
    selectable: Cell<usize>,
    alone: Cell<usize>,
}

struct SelectedPrograms {
    programs: Vec<(Rc<dyn CompiledSolveExpression>, usize)>,
    declines: bool,
}

impl CompiledSolveExpression for SelectedPrograms {
    fn call_program_outputs(
        &self,
        program: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<bool, RuntimeSolveError> {
        if self.declines {
            return Ok(false);
        }
        let (code, outputs) = &self.programs[program];
        out.clear();
        out.resize(*outputs, 0.0);
        code.call(y, p, t, tables, out)?;
        Ok(true)
    }

    fn call(
        &self,
        _: &[f64],
        _: &[f64],
        _: f64,
        _: &[rumoca_core::ExternalTableData],
        _: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        Err(RuntimeSolveError::solve_ir(
            "a target value never runs its whole shared block",
        ))
    }
}

impl SolveExecutionBackend for SelectingBackend {
    fn selects_programs(&self) -> bool {
        self.selects
    }

    fn compile_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        self.alone.set(self.alone.get() + 1);
        super::super::test_kernels::ReferenceBackend.compile_expression(block)
    }

    fn compile_selectable_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        self.selectable.set(self.selectable.get() + 1);
        let programs = block
            .programs()
            .iter()
            .enumerate()
            .map(|(index, program)| {
                let span = block.program_span(index).expect("a spanned program");
                let alone = solve::ScalarProgramBlock::with_program_spans(
                    vec![program.clone()],
                    vec![span],
                )
                .expect("one program of a valid block");
                let outputs = alone.output_count();
                super::super::test_kernels::ReferenceBackend
                    .compile_expression(&alone)
                    .map(|code| (code, outputs))
            })
            .collect::<Result<_, _>>()?;
        Ok(Rc::new(SelectedPrograms {
            programs,
            declines: self.declines,
        }))
    }
}

/// Rows `y[i] * p[i] - (i + 2)`, each with one guarded target.
fn scaled_rows(count: usize) -> PreparedScalarProgramBlock {
    let rows = (0..count)
        .map(|index| {
            vec![
                solve::LinearOp::LoadY { dst: 0, index },
                solve::LinearOp::LoadP { dst: 1, index },
                solve::LinearOp::Binary {
                    dst: 2,
                    op: solve::BinaryOp::Mul,
                    lhs: 0,
                    rhs: 1,
                },
                solve::LinearOp::Const {
                    dst: 3,
                    value: index as f64 + 2.0,
                },
                solve::LinearOp::Binary {
                    dst: 4,
                    op: solve::BinaryOp::Sub,
                    lhs: 2,
                    rhs: 3,
                },
                solve::LinearOp::StoreOutput { src: 4 },
            ]
        })
        .collect();
    PreparedScalarProgramBlock::new(spanned_block(rows, "shared_target_block.mo")).unwrap()
}

/// A backend that selects programs compiles every plan of one preparation as
/// one block, and each query returns the bits its own block returns, with its
/// own coefficient check.
#[test]
fn a_selecting_backend_compiles_one_block_with_the_per_plan_values() {
    const ROWS: usize = 5;
    let source = scaled_rows(ROWS);
    let candidates = || (0..ROWS).map(|row| (row, row));
    let prepare = |backend: &SelectingBackend| {
        super::super::compiled_targets::TargetQueries::prepare(
            &source,
            candidates(),
            backend,
            RowEvalContext::default(),
        )
        .unwrap()
    };
    let per_plan = SelectingBackend::default();
    let shared = SelectingBackend {
        selects: true,
        ..SelectingBackend::default()
    };
    let (reference, queries) = (prepare(&per_plan), prepare(&shared));
    assert_eq!((per_plan.selectable.get(), per_plan.alone.get()), (0, ROWS));
    assert_eq!((shared.selectable.get(), shared.alone.get()), (1, 0));

    let y = [1e30; ROWS];
    let p = [3.0, -7.0, 1e-20, 0.3, 11.0];
    for row in 0..ROWS {
        let call = |queries: &super::super::compiled_targets::TargetQueries| {
            queries
                .call((row, 0, row), (&y, &p, 0.0), RowEvalContext::default())
                .unwrap()
                .expect("an issued target query")
        };
        assert_eq!(call(&queries).to_bits(), call(&reference).to_bits());
        assert_eq!(call(&queries), (row as f64 + 2.0) / p[row]);
    }
    let mut singular = p;
    singular[3] = 0.0;
    for row in 0..ROWS {
        let outcome = queries.call(
            (row, 0, row),
            (&y, &singular, 0.0),
            RowEvalContext::default(),
        );
        if row == 3 {
            assert!(matches!(
                outcome,
                Err(RuntimeSolveError::RefreshTargetSingular {
                    row: 3,
                    target_y_index: 3,
                    ..
                })
            ));
        } else {
            assert!(outcome.unwrap().is_some());
        }
    }
}

/// A shared block that does not run a selected program is an error, never a
/// whole-block call.
#[test]
fn a_shared_block_that_declines_its_selected_program_is_an_error() {
    let source = scaled_rows(3);
    let backend = SelectingBackend {
        selects: true,
        declines: true,
        ..SelectingBackend::default()
    };
    let queries = super::super::compiled_targets::TargetQueries::prepare(
        &source,
        (0..3).map(|row| (row, row)),
        &backend,
        RowEvalContext::default(),
    )
    .unwrap();
    assert_eq!((backend.selectable.get(), backend.alone.get()), (1, 0));
    assert!(
        queries
            .call(
                (1, 0, 1),
                (&[1.0; 3], &[2.0; 3], 0.0),
                RowEvalContext::default()
            )
            .is_err()
    );
}

/// The selected programs refuse a whole-block call, so the selecting tests
/// above pass only if preparation and queries run each program alone.
#[test]
fn selected_programs_refuse_a_whole_block_call() {
    let programs = SelectedPrograms {
        programs: Vec::new(),
        declines: false,
    };
    let mut out = [0.0; 1];
    let refused = programs
        .call(&[], &[], 0.0, &[], &mut out)
        .expect_err("a whole shared block never runs");
    assert!(
        refused
            .to_string()
            .contains("never runs its whole shared block"),
        "{refused}"
    );
}

/// One plan has nothing to share a block with and is compiled alone.
#[test]
fn a_single_plan_is_compiled_alone_by_a_selecting_backend() {
    let source = scaled_rows(1);
    let backend = SelectingBackend {
        selects: true,
        ..SelectingBackend::default()
    };
    let queries = super::super::compiled_targets::TargetQueries::prepare(
        &source,
        [(0, 0)],
        &backend,
        RowEvalContext::default(),
    )
    .unwrap();
    assert_eq!((backend.selectable.get(), backend.alone.get()), (0, 1));
    assert_eq!(
        queries
            .call((0, 0, 0), (&[9.0], &[4.0], 0.0), RowEvalContext::default())
            .unwrap(),
        Some(0.5)
    );
}
