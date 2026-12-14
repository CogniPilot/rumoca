//! Factory/reuse witnesses using explicit interpreted test kernels, not codegen proof.
use super::*;
use std::cell::Cell;

#[derive(Default)]
struct CompactBackend {
    expression: Cell<usize>,
    compact_expression: Cell<usize>,
    compact_jacobian: Cell<usize>,
    decline_compact_expression: Cell<bool>,
}

impl SolveExecutionBackend for CompactBackend {
    fn compile_expression(
        &self,
        source: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        self.expression.set(self.expression.get() + 1);
        test_kernels::expression(source).map_err(Into::into)
    }
    fn compile_compute_expression(
        &self,
        source: &solve::ComputeBlock,
    ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, String> {
        self.compact_expression
            .set(self.compact_expression.get() + 1);
        if self.decline_compact_expression.get() {
            return Ok(None);
        }
        test_kernels::expression(
            &to_scalar_program_block(source).map_err(|error| error.to_string())?,
        )
        .map(Some)
    }
    fn compile_compute_jacobian_expression(
        &self,
        source: &solve::ComputeBlock,
    ) -> Result<Option<Rc<dyn CompiledSolveJacobianExpression>>, String> {
        self.compact_jacobian.set(self.compact_jacobian.get() + 1);
        test_kernels::jacobian(&to_scalar_program_block(source).map_err(|error| error.to_string())?)
            .map(Some)
    }
}

fn constants(values: &[f64]) -> solve::ScalarProgramBlock {
    spanned_block(
        values
            .iter()
            .map(|&value| {
                vec![
                    solve::LinearOp::Const { dst: 0, value },
                    solve::LinearOp::StoreOutput { src: 0 },
                ]
            })
            .collect(),
        "compact-owner.mo",
    )
}

#[test]
fn evaluation_primal_compiles_compact_only_when_fresh_and_reuses_exact_programs() {
    let native = Rc::new(CompactBackend::default());
    let recorded = Rc::new(test_kernels::recording::RecordingBackend::new(
        native.clone(),
    ));
    let backend: Rc<dyn SolveExecutionBackend> = recorded.clone();
    let source = constants(&[7.0, 11.0]);
    let compute = solve::ComputeBlock::from_scalar_program_block(source.clone());
    let first = EvaluationPrimal::prepare(
        "factory derivative",
        source.clone(),
        Some(&compute),
        Some(&backend),
        None,
    )
    .unwrap();
    assert!(
        first.reference().is_none(),
        "a compiled owner cannot issue a reverse interpreter"
    );
    let scalar_before = native.expression.get();
    let same = EvaluationPrimal::prepare(
        "factory derivative",
        source.clone(),
        Some(&compute),
        Some(&backend),
        Some(&first),
    )
    .unwrap();
    assert_eq!(native.compact_expression.get(), 1);
    assert_eq!(native.expression.get(), scalar_before);
    let changed = constants(&[7.0, 13.0]);
    let changed_compute = solve::ComputeBlock::from_scalar_program_block(changed.clone());
    let changed = EvaluationPrimal::prepare(
        "factory derivative",
        changed,
        Some(&changed_compute),
        Some(&backend),
        Some(&same),
    )
    .unwrap();
    assert_eq!(
        native.compact_expression.get(),
        1,
        "a replacement must not recompile the whole compact source"
    );
    assert_eq!(
        native.expression.get(),
        scalar_before + 1,
        "only the replaced program needs scalar lowering"
    );
    let mut out = [0.0; 2];
    changed
        .eval(
            RowEvalPoint {
                y: &[],
                p: &[],
                t: 0.0,
            },
            RowEvalContext::default(),
            &mut out,
        )
        .unwrap();
    assert_eq!(out, [7.0, 13.0]);
    assert_eq!(recorded.requests(), (0, 0, 0));
}

/// The derivative owner only ever evaluates its whole object. Preparing it
/// lowers that object and no scalar copy of its rows: not the rows as one
/// selectable module, and not one module per row.
#[test]
fn evaluation_primal_lowers_only_its_whole_object() {
    let native = Rc::new(CompactBackend::default());
    let backend: Rc<dyn SolveExecutionBackend> = native.clone();
    let source = constants(&[7.0, 11.0, 13.0]);
    let compute = solve::ComputeBlock::from_scalar_program_block(source.clone());
    let owner = EvaluationPrimal::prepare(
        "factory derivative",
        source,
        Some(&compute),
        Some(&backend),
        None,
    )
    .unwrap();
    assert_eq!(
        (native.compact_expression.get(), native.expression.get()),
        (1, 0),
        "(compact objects, scalar lowerings)"
    );
    let mut out = [0.0; 3];
    owner
        .eval(
            RowEvalPoint {
                y: &[],
                p: &[],
                t: 0.0,
            },
            RowEvalContext::default(),
            &mut out,
        )
        .unwrap();
    assert_eq!(out, [7.0, 11.0, 13.0]);
    assert_eq!(native.expression.get(), 0, "evaluation lowers nothing");
}

fn evaluated<const N: usize>(owner: &EvaluationPrimal) -> [f64; N] {
    let mut out = [0.0; N];
    owner
        .eval(
            RowEvalPoint {
                y: &[],
                p: &[],
                t: 0.0,
            },
            RowEvalContext::default(),
            &mut out,
        )
        .unwrap();
    out
}

/// Without a compute block the owner's whole object is the scalar view
/// lowered once. It is not lowered again as a selectable module, nor row by
/// row.
#[test]
fn evaluation_primal_without_a_compute_block_lowers_one_object() {
    let native = Rc::new(CompactBackend::default());
    let backend: Rc<dyn SolveExecutionBackend> = native.clone();
    let owner = EvaluationPrimal::prepare(
        "factory derivative",
        constants(&[7.0, 11.0, 13.0]),
        None,
        Some(&backend),
        None,
    )
    .unwrap();
    assert_eq!(
        (native.compact_expression.get(), native.expression.get()),
        (0, 1),
        "(compact objects, scalar lowerings)"
    );
    assert_eq!(evaluated::<3>(&owner), [7.0, 11.0, 13.0]);
    assert_eq!(native.expression.get(), 1, "evaluation lowers nothing");
}

/// A chart alternate that replaces two of five rows lowers those two rows
/// once, as one whole object, beside the primary's compact object: no
/// selectable copy of them and no row alone. Its whole evaluation is the
/// primary's with the replaced rows written over.
#[test]
fn evaluation_primal_alternate_lowers_its_replaced_rows_as_one_whole_object() {
    let native = Rc::new(CompactBackend::default());
    let backend: Rc<dyn SolveExecutionBackend> = native.clone();
    let source = constants(&[7.0, 11.0, 13.0, 17.0, 19.0]);
    let compute = solve::ComputeBlock::from_scalar_program_block(source.clone());
    let primary = EvaluationPrimal::prepare(
        "factory derivative",
        source,
        Some(&compute),
        Some(&backend),
        None,
    )
    .unwrap();
    assert_eq!(
        (native.compact_expression.get(), native.expression.get()),
        (1, 0)
    );

    let changed = constants(&[7.0, 23.0, 13.0, 29.0, 19.0]);
    let changed_compute = solve::ComputeBlock::from_scalar_program_block(changed.clone());
    let alternate = EvaluationPrimal::prepare(
        "factory derivative",
        changed,
        Some(&changed_compute),
        Some(&backend),
        Some(&primary),
    )
    .unwrap();
    assert_eq!(
        (native.compact_expression.get(), native.expression.get()),
        (1, 1),
        "the compact source is not lowered again, and the two replaced rows are lowered once"
    );
    assert_eq!(evaluated::<5>(&alternate), [7.0, 23.0, 13.0, 29.0, 19.0]);
    assert_eq!(evaluated::<5>(&primary), [7.0, 11.0, 13.0, 17.0, 19.0]);
    assert_eq!(native.expression.get(), 1, "evaluation lowers nothing");
}

#[test]
fn evaluation_directional_preserves_compact_lowering_and_explicit_reference() {
    let native = Rc::new(CompactBackend::default());
    let recorded = Rc::new(test_kernels::recording::RecordingBackend::new(
        native.clone(),
    ));
    let backend: Rc<dyn SolveExecutionBackend> = recorded.clone();
    let source = constants(&[17.0]);
    let compute = solve::ComputeBlock::from_scalar_program_block(source.clone());
    let compiled = EvaluationDirectional::prepare(
        "factory initial JVP",
        source.clone(),
        Some(&compute),
        Some(&backend),
        None,
    )
    .unwrap();
    let reference =
        EvaluationDirectional::prepare("reference initial JVP", source, Some(&compute), None, None)
            .unwrap();
    let inputs = solve_eval::JacobianEvalInputs {
        y: &[],
        p: &[],
        t: 0.0,
        seed: &[],
    };
    let (mut actual, mut expected) = ([0.0], [0.0]);
    compiled
        .eval(inputs, RowEvalContext::default(), &mut actual)
        .unwrap();
    reference
        .eval(inputs, RowEvalContext::default(), &mut expected)
        .unwrap();
    assert_eq!(actual, expected);
    assert_eq!(actual, [17.0]);
    assert_eq!(native.compact_jacobian.get(), 1);
    assert_eq!(
        recorded.requests(),
        (0, 0, 0),
        "compact admission must not request a scalar JVP"
    );
}

pub(super) struct WholeDerivativeBackend {
    pub(super) admit: Result<bool, &'static str>,
    pub(super) scalar_preparations: Cell<usize>,
}

impl SolveExecutionBackend for WholeDerivativeBackend {
    fn compile_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        test_kernels::expression(block).map_err(Into::into)
    }

    fn compile_assignment_schedule(
        &self,
        source: &solve::ComputeBlock,
        owners: &solve::ContinuousRefreshOwners,
        schedule: &solve::ExactRefreshAssignmentSchedule,
    ) -> Result<Rc<dyn CompiledSolveAssignmentSchedule>, String> {
        test_kernels::ReferenceBackend.compile_assignment_schedule(source, owners, schedule)
    }

    fn compile_compute_jacobian_expression(
        &self,
        block: &solve::ComputeBlock,
    ) -> Result<Option<Rc<dyn CompiledSolveJacobianExpression>>, String> {
        if !self.admit.map_err(str::to_owned)? {
            return Ok(None);
        }
        test_kernels::compute_jacobian(block).map(Some)
    }

    fn compile_jacobian_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveJacobianExpression>, crate::CompileRefusal> {
        self.scalar_preparations
            .set(self.scalar_preparations.get() + 1);
        test_kernels::jacobian(block).map_err(Into::into)
    }
}

#[test]
fn derivative_owner_prepares_only_the_selected_path() {
    let scalar = spanned_block(
        vec![vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 1 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]],
        "derivative-owner.mo",
    );
    let artifacts = solve::ContinuousSolveArtifacts {
        compact_full_jacobian_v: Some(std::sync::Arc::new(
            solve::ComputeBlock::from_scalar_program_block(scalar),
        )),
        ..Default::default()
    };
    for (admit, expected_scalar_preparations) in
        [(Ok(true), 0), (Ok(false), 1), (Err("derivative error"), 0)]
    {
        let backend = Rc::new(WholeDerivativeBackend {
            admit,
            scalar_preparations: Cell::new(0),
        });
        let adapter: Rc<dyn SolveExecutionBackend> = backend.clone();
        let owner = DerivativeDirectional::prepare(&artifacts, Some(&adapter), None);
        assert_eq!(
            backend.scalar_preparations.get(),
            expected_scalar_preparations
        );
        if admit.is_err() {
            assert!(
                matches!(owner, Err(EvalSolveError::CompiledExecution { span: Some(span), message })
                if span == test_span("derivative-owner.mo") && message.contains("derivative error"))
            );
            continue;
        }
        let mut actual = [0.0];
        owner
            .unwrap()
            .eval(
                solve_eval::JacobianEvalInputs {
                    y: &[],
                    p: &[],
                    t: 0.0,
                    seed: &[2.0, -4.0],
                },
                RowEvalContext::default(),
                &mut actual,
            )
            .unwrap();
        assert_eq!(actual, [-4.0]);
    }
}

fn state_dependent_derivative_map() -> solve::ComputeBlock {
    use solve::LinearOp::{Binary, LoadY, StoreOutput};
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: 2,
            step: 1,
        }],
    };
    solve::ComputeBlock {
        nodes: vec![solve::ComputeNode::Map {
            domain,
            output_map: solve::TensorOutputMap {
                start: 1,
                strides: vec![solve::AffineStencilIndexStrideTerm {
                    dimension: 0,
                    stride: -1,
                }],
            },
            base_ops: vec![
                LoadY { dst: 0, index: 0 },
                Binary {
                    dst: 1,
                    op: solve::BinaryOp::Mul,
                    lhs: 0,
                    rhs: 0,
                },
                StoreOutput { src: 1 },
            ],
            load_strides: vec![solve::AffineStencilLoadStride {
                op_position: 0,
                terms: vec![solve::AffineStencilIndexStrideTerm {
                    dimension: 0,
                    stride: 1,
                }],
            }],
            const_strides: vec![],
            metadata: Default::default(),
            span: test_span("state-dependent-jvp.mo"),
        }],
    }
}

#[test]
fn native_derivative_only_keeps_the_scalar_view_on_a_decline() {
    let native = Rc::new(CompactBackend::default());
    let backend: Rc<dyn SolveExecutionBackend> = native.clone();
    let continuous = solve::ContinuousSolveSystem {
        derivative_rhs: state_dependent_derivative_map(),
        ..Default::default()
    };
    for decline in [false, true] {
        native.decline_compact_expression.set(decline);
        let owner = DerivativePrimal::prepare(&continuous, Some(&backend), None).unwrap();
        assert_eq!(owner.scalar_source().is_some(), decline);
        let mut out = [0.0; 2];
        owner
            .eval(
                RowEvalPoint {
                    y: &[2.0, 3.0],
                    p: &[],
                    t: 0.0,
                },
                RowEvalContext::default(),
                &mut out,
            )
            .unwrap();
        assert_eq!(out, [9.0, 4.0]);
    }
    assert_eq!(
        (native.compact_expression.get(), native.expression.get()),
        (2, 1)
    );
}

#[test]
fn interpreted_derivative_keeps_state_dependent_jvp_in_domain_order() {
    let map = state_dependent_derivative_map();
    let jvp = rumoca_eval_solve::ad::lower_compute_block_full_jvp(&map, 2).unwrap();
    let artifacts = solve::ContinuousSolveArtifacts {
        compact_full_jacobian_v: Some(std::sync::Arc::new(jvp)),
        ..Default::default()
    };
    let owner = DerivativeDirectional::prepare(&artifacts, None, None).unwrap();
    assert!(matches!(owner, DerivativeDirectional::Interpreted(_)));
    let mut out = [0.0; 2];
    for (y, expected) in [([2.0, 3.0], [30.0, 28.0]), ([4.0, -1.0], [-10.0, 56.0])] {
        owner
            .eval(
                solve_eval::JacobianEvalInputs {
                    y: &y,
                    p: &[],
                    t: 0.0,
                    seed: &[7.0, 5.0],
                },
                RowEvalContext::default(),
                &mut out,
            )
            .unwrap();
        assert_eq!(out, expected);
    }
}
