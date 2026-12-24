#[cfg(feature = "solver-rk45")]
mod assertion_calls;
mod authored_models;
mod conditional_ranges;
mod initial_seed_rows;
mod linear_solve;
mod observations;
mod outer_scalar_fold;
mod refusal_provenance;
mod shared_scratch;
// A native host admits no engine for compiled schedules.
#[cfg(not(target_arch = "wasm32"))]
mod torn_tangents;
mod tuples;
use super::*;
use rumoca_core::{SourceId, Span};
use rumoca_ir_solve::LinearOp;
use rumoca_solver::SolveExecutionBackend;

#[test]
fn wasm_backend_rejects_a_foreign_call_table_during_context_admission() {
    let model = rumoca_ir_solve::SolveModel::default();
    let backend = WasmExecutionBackend::new(
        model.problem.layout.clone(),
        Rc::new(model.pure_calls.clone()),
    );
    assert!(backend.validate_model_context(&model).is_ok());
    assert!(backend.validate_model_context(&model.clone()).is_ok());
    let foreign = rumoca_ir_solve::SolveModel::default();
    assert_eq!(foreign.pure_calls, model.pure_calls);
    assert!(!foreign.pure_calls.shares_table_owner(&model.pure_calls));
    assert!(
        backend.validate_model_context(&foreign).is_err(),
        "portable code must remain bound to its original call-table owner"
    );
    let error =
        rumoca_solver::SolveRuntime::new_with_execution_backend(&foreign, Some(Rc::new(backend)))
            .err()
            .expect("foreign portable context must reject runtime construction");
    assert!(matches!(
        error,
        rumoca_eval_solve::EvalSolveError::CompiledExecution { .. }
    ));
}

#[test]
fn wasm_backend_rejects_a_changed_layout_with_the_original_call_owner() {
    let model = rumoca_ir_solve::SolveModel::default();
    let backend = WasmExecutionBackend::new(
        model.problem.layout.clone(),
        Rc::new(model.pure_calls.clone()),
    );
    let mut changed = model.clone();
    changed.problem.layout = VarLayout::from_parts(Default::default(), 1, 0);
    assert!(changed.pure_calls.shares_table_owner(&model.pure_calls));
    assert!(backend.validate_model_context(&changed).is_err());
}

#[test]
fn wasm_backend_selection_retains_the_declared_engine_for_a_supported_model() {
    let mut compiler = rumoca_compile::Session::new(Default::default());
    compiler.update_document(
        "input.mo",
        "model Supported Real x(start=1, fixed=true); equation der(x)=-x; end Supported;",
    );
    let compiled = compiler.compile_model("Supported").unwrap();
    let options = rumoca_solver::SimOptions::default();
    let lowered =
        crate::lower_correlated_for_simulation_with_overrides(&compiled.dae, &options).unwrap();
    assert_eq!(
        execution_receipt(&options, lowered.model()).engine,
        rumoca_solver::SimExecutionEngine::WasmProgram
    );
    assert!(
        admitted_native_execution_backend(&options, lowered.model())
            .unwrap()
            .is_some()
    );
    let backend = Rc::new(WasmExecutionBackend::new(
        lowered.model().problem.layout.clone(),
        Rc::new(lowered.model().pure_calls.clone()),
    ));
    rumoca_solver::SolveRuntime::new_with_execution_backend(lowered.model(), Some(backend))
        .expect("the portable backend must prepare the entire supported model");
}

#[test]
fn selectable_expression_refuses_an_unlowered_program_before_any_execution() {
    let span = Span::from_offsets(SourceId::from_source_name("cold_program.mo"), 3, 17);
    let source = ScalarProgramBlock::with_program_spans(
        vec![
            vec![
                LinearOp::Const { dst: 0, value: 4.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            vec![
                LinearOp::Const { dst: 0, value: 0.0 },
                LinearOp::LoadIndexedP {
                    dst: 1,
                    base: 0,
                    count: 1,
                    index: 0,
                },
                LinearOp::StoreOutput { src: 1 },
            ],
        ],
        vec![span; 2],
    )
    .unwrap();
    let layout = VarLayout::from_parts(Default::default(), 2, 1);
    assert!(
        WasmExpression::compile(
            &source,
            &layout,
            &rumoca_ir_solve::SolvePureCallTable::default()
        )
        .is_err(),
        "a runnable expression must not retain unlowered cold programs"
    );
}

#[test]
fn complete_expression_owns_code_for_every_original_program() {
    use rumoca_solver::CompiledSolveExpression;

    let span = Span::from_offsets(SourceId::from_source_name("supported_programs.mo"), 3, 17);
    let source = ScalarProgramBlock::with_output_indices(
        vec![
            vec![
                LinearOp::Const {
                    dst: 0,
                    value: -0.0,
                },
                LinearOp::StoreOutput { src: 0 },
            ],
            vec![
                LinearOp::Const { dst: 0, value: 9.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
        ],
        vec![span; 2],
        vec![7, 2],
    )
    .unwrap();
    let layout = VarLayout::from_parts(Default::default(), 2, 1);
    let compiled = WasmExpression::compile(
        &source,
        &layout,
        &rumoca_ir_solve::SolvePureCallTable::default(),
    )
    .unwrap();
    assert_eq!(compiled.selected.len(), source.row_count());
    assert_eq!(compiled.source.output_indices(), source.output_indices());
    assert!(
        compiled
            .selected
            .iter()
            .all(|entry| !entry.0.code().unwrap().module_bytes().is_empty())
    );
    let mut actual = [123.0; 8];
    compiled
        .call(&[0.0; 2], &[0.0], 0.0, &[], &mut actual)
        .unwrap();
    assert_eq!(
        actual.map(f64::to_bits),
        [0.0, 0.0, 9.0, 0.0, 0.0, 0.0, 0.0, -0.0].map(f64::to_bits)
    );
}

#[test]
fn products_share_their_batch_layout_and_keep_no_copy_of_their_own() {
    let layout = VarLayout::from_parts(Default::default(), 2, 1);
    let backend = WasmExecutionBackend::new(
        layout.clone(),
        Rc::new(rumoca_ir_solve::SolvePureCallTable::default()),
    );
    let span = Span::from_offsets(SourceId::from_source_name("shared_layout.mo"), 3, 17);
    let source = ScalarProgramBlock::with_program_spans(
        vec![vec![
            LinearOp::LoadY { dst: 0, index: 1 },
            LinearOp::StoreOutput { src: 0 },
        ]],
        vec![span],
    )
    .unwrap();
    let shared = backend.batch.layout();
    // Issued from the backend's own layout or from an equal copy of it.
    for issued in [backend.layout(), &layout, backend.layout()] {
        let expression =
            WasmExpression::compile_deferred(&source, issued, &backend.batch, None).unwrap();
        assert!(Rc::ptr_eq(&expression.layout, shared));
    }
    assert!(
        WasmExpression::compile_deferred(
            &source,
            &VarLayout::from_parts(Default::default(), 3, 1),
            &backend.batch,
            None
        )
        .is_err()
    );
    // A product holding a layout by value would be at least one layout wide.
    let layout_size = std::mem::size_of::<VarLayout>();
    assert!(std::mem::size_of::<super::super::target_values::WasmTargetValues>() < layout_size);
    assert!(
        std::mem::size_of::<assignments::WasmAssignments>()
            - std::mem::size_of::<rumoca_exec_wasm::CompiledExactAssignmentWasm>()
            < layout_size
    );
}
