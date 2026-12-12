use super::*;
use rumoca_eval_solve::JacobianEvalInputs;
use rumoca_ir_solve as solve;

#[test]
fn bound_numeric_and_directional_index_faults_keep_original_program_spans_and_recover() {
    let source = ScalarProgramBlock::with_program_spans(
        vec![vec![
            LinearOp::Const { dst: 0, value: 7.0 },
            LinearOp::LoadY { dst: 1, index: 0 },
            LinearOp::LoadIndexedRegister {
                dst: 2,
                base: 0,
                stride: 1,
                dimensions: vec![1].into(),
                indices: vec![solve::TensorIndex::Runtime(1)].into(),
            },
            LinearOp::StoreOutput { src: 2 },
        ]],
        vec![fixture_span()],
    )
    .unwrap();
    let primal = compile_selectable_expression_scalar_program_block(&source, None)
        .unwrap()
        .bind_program(&source, 0)
        .unwrap()
        .unwrap();
    let directional = compile_jacobian_scalar_program_block(&source)
        .unwrap()
        .bind_program(&source, 0)
        .unwrap();
    let mut output = [19.0];
    let error = primal.call(&[2.0], &[], 0.0, &[], &mut output).unwrap_err();
    assert!(
        matches!(error, CompileError::SourceOperation { kind: NativeSourceFault::TensorIndex, span: Some(span), .. } if span == fixture_span())
    );
    assert_eq!(output, [19.0]);
    let error = directional
        .call(
            JacobianEvalInputs {
                y: &[2.0],
                p: &[],
                t: 0.0,
                seed: &[],
            },
            &[],
            &mut output,
        )
        .unwrap_err();
    assert!(
        matches!(error, CompileError::SourceOperation { kind: NativeSourceFault::TensorIndex, span: Some(span), .. } if span == fixture_span())
    );
    assert_eq!(output, [19.0]);
    assert!(matches!(
        primal.call(&[], &[], 0.0, &[], &mut output),
        Err(CompileError::Input(_))
    ));
    primal.call(&[1.0], &[], 0.0, &[], &mut output).unwrap();
    assert_eq!(output, [7.0]);
    directional
        .call(
            JacobianEvalInputs {
                y: &[1.0],
                p: &[],
                t: 0.0,
                seed: &[],
            },
            &[],
            &mut output,
        )
        .unwrap();
    assert_eq!(output, [7.0]);
}

fn indexed_owner() -> solve::SolvePureCallTable {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
    let tensor =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(arithmetic), vec![2]).unwrap();
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(arithmetic));
    let inner = rumoca_core::Span::from_offsets(fixture_span().source, 23, 29);
    solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![tensor, integer],
            vec![solve::SolvePureCallOutput::result(real)],
            inner,
            |body, inputs, outputs| {
                let aggregate = body.load(inputs[0], inner)?;
                let index = body.load(inputs[1], inner)?;
                let result = body.project_element_dynamic(aggregate, &[index], inner)?;
                body.store(outputs[0], result, inner)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn bound_program_fallback_never_replaces_an_exact_callee_operation_span() {
    let table = indexed_owner();
    let calls = compile_pure_call_table(&table).unwrap();
    let inner = table.owners()[0].provenance();
    assert_ne!(inner, fixture_span());
    let source = ScalarProgramBlock::with_program_spans(
        vec![vec![
            LinearOp::LoadY { dst: 0, index: 0 },
            LinearOp::LoadY { dst: 1, index: 1 },
            LinearOp::LoadY { dst: 2, index: 2 },
            LinearOp::PureCall {
                dst_start: 3,
                input_starts: vec![0, 2].into(),
                site: table.owners()[0].call_site(),
            },
            LinearOp::StoreOutput { src: 3 },
        ]],
        vec![fixture_span()],
    )
    .unwrap();
    let compiled =
        compile_selectable_expression_scalar_program_block(&source, Some(&calls)).unwrap();
    let mut output = [19.0];
    let CompileError::SourceOperation {
        kind,
        message,
        span: Some(span),
    } = compiled
        .call(&[7.0, 11.0, 3.0], &[], 0.0, &mut output)
        .unwrap_err()
    else {
        panic!("callee reports its exact source operation");
    };
    assert_eq!(span, inner);
    let primal = compiled.bind_program(&source, 0).unwrap().unwrap();
    let jvp = compile_jacobian_scalar_program_block_with_pure_calls(&source, &calls)
        .unwrap()
        .bind_program(&source, 0)
        .unwrap();
    for error in [
        primal
            .call(&[7.0, 11.0, 3.0], &[], 0.0, &[], &mut output)
            .unwrap_err(),
        jvp.call(
            JacobianEvalInputs {
                y: &[7.0, 11.0, 3.0],
                p: &[],
                t: 0.0,
                seed: &[],
            },
            &[],
            &mut output,
        )
        .unwrap_err(),
    ] {
        assert!(
            matches!(error, CompileError::SourceOperation { kind: actual, message: text, span: Some(span) } if actual == kind && span == inner && text == message)
        );
        assert_eq!(output, [19.0]);
    }
    primal
        .call(&[7.0, 11.0, 2.0], &[], 0.0, &[], &mut output)
        .unwrap();
    assert_eq!(output, [11.0]);
}

/// A program that calls a pure function keeps its scratch frame: its call
/// inputs and outputs live in scratch, and the callee, whose typed body always
/// has a tape, enters a frame of its own beneath it. A program beside it with
/// no scratch loses its frame. The whole call and both bound entries agree.
#[test]
fn a_program_calling_a_pure_function_keeps_its_frame() {
    let table = indexed_owner();
    let calls = compile_pure_call_table(&table).unwrap();
    let source = ScalarProgramBlock::with_program_spans(
        vec![
            vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::LoadY { dst: 1, index: 1 },
                LinearOp::LoadY { dst: 2, index: 2 },
                LinearOp::PureCall {
                    dst_start: 3,
                    input_starts: vec![0, 2].into(),
                    site: table.owners()[0].call_site(),
                },
                LinearOp::StoreOutput { src: 3 },
            ],
            vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::StoreOutput { src: 0 },
            ],
        ],
        vec![fixture_span(), fixture_span()],
    )
    .unwrap();
    let before = crate::emit::elided_frames_on_this_thread();
    let compiled =
        compile_selectable_expression_scalar_program_block(&source, Some(&calls)).unwrap();
    assert_eq!(
        crate::emit::elided_frames_on_this_thread() - before,
        2,
        "the program without a pure call and the whole-call batch lose their frame"
    );
    let y = [7.0, 11.0, 2.0];
    let mut whole = [f64::NAN; 2];
    compiled.call(&y, &[], 0.0, &mut whole).unwrap();
    assert_eq!(whole, [11.0, 7.0]);
    for (program, expected) in whole.into_iter().enumerate() {
        let bound = compiled.bind_program(&source, program).unwrap().unwrap();
        let mut output = [f64::NAN];
        bound.call(&y, &[], 0.0, &[], &mut output).unwrap();
        assert_eq!(output[0].to_bits(), expected.to_bits(), "program {program}");
    }
}

/// Every entry starts its frame stack at the bound Solve IR issues for the
/// programs it runs, in the form it compiles them, plus the call table's
/// reservation; so a program whose pure calls enter a callee frame beneath
/// its own runs without linking a second chunk: through the whole call, its
/// bound entry and its tangent.
#[test]
fn entries_sized_from_issued_frame_bounds_never_grow() {
    let table = indexed_owner();
    let calls = compile_pure_call_table(&table).unwrap();
    // Eight calls, each with its own argument tape, so the program's own
    // frame outweighs the callee's and neither bound alone covers the run.
    let mut program = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::LoadY { dst: 1, index: 1 },
        LinearOp::LoadY { dst: 2, index: 2 },
    ];
    for call in 0..8 {
        program.push(LinearOp::PureCall {
            dst_start: 3 + call,
            input_starts: vec![0, 2].into(),
            site: table.owners()[0].call_site(),
        });
    }
    program.push(LinearOp::StoreOutput { src: 10 });
    let source =
        ScalarProgramBlock::with_program_spans(vec![program], vec![fixture_span()]).unwrap();
    let reservation = table.largest_frame_reservation();
    assert!(reservation > 0);
    let issued = |form| {
        let cells = solve::frame_cells_bound(&source.programs()[0], form) + reservation;
        usize::try_from(cells).unwrap()
    };
    let before = crate::emit::grown_chunks_on_this_thread();
    let y = [7.0, 11.0, 1.0];
    let compiled =
        compile_selectable_expression_scalar_program_block(&source, Some(&calls)).unwrap();
    let mut output = [f64::NAN];
    compiled.call(&y, &[], 0.0, &mut output).unwrap();
    assert_eq!(output, [7.0], "index 1 projects the first element");
    let bound = compiled.bind_program(&source, 0).unwrap().unwrap();
    bound.call(&y, &[], 0.0, &[], &mut output).unwrap();
    let tangent = compile_jacobian_scalar_program_block_with_pure_calls(&source, &calls).unwrap();
    // Each entry's first chunk is exactly the issued bound in its form plus
    // the reservation: neither may be left out.
    let value = issued(solve::SolveFrameForm::Value);
    assert!(
        compiled
            .jit
            .first_chunk_cells()
            .iter()
            .all(|&cells| cells == value),
        "{:?} against {value}",
        compiled.jit.first_chunk_cells()
    );
    let tangent_cells = issued(solve::SolveFrameForm::Tangent);
    assert!(tangent_cells > value);
    assert!(
        tangent
            .jit
            .first_chunk_cells()
            .iter()
            .all(|&cells| cells == tangent_cells),
        "{:?} against {tangent_cells}",
        tangent.jit.first_chunk_cells()
    );
    let jvp = tangent.bind_program(&source, 0).unwrap();
    jvp.call(
        JacobianEvalInputs {
            y: &y,
            p: &[],
            t: 0.0,
            seed: &[1.0, 0.0, 0.0],
        },
        &[],
        &mut output,
    )
    .unwrap();
    assert_eq!(
        crate::emit::grown_chunks_on_this_thread() - before,
        0,
        "an entry sized from its issued bound links no further chunk"
    );
}

/// An entry's outermost frame bumps from the first chunk that the lease points
/// `top` and `end` at: after the first invocation has grown that chunk, further
/// invocations of the same entry make no host growth call at all.
#[test]
fn repeated_invocations_bump_the_outermost_frame_inline() {
    let table = indexed_owner();
    let calls = compile_pure_call_table(&table).unwrap();
    let source = ScalarProgramBlock::with_program_spans(
        vec![vec![
            LinearOp::LoadY { dst: 0, index: 0 },
            LinearOp::LoadY { dst: 1, index: 1 },
            LinearOp::LoadY { dst: 2, index: 2 },
            LinearOp::PureCall {
                dst_start: 3,
                input_starts: vec![0, 2].into(),
                site: table.owners()[0].call_site(),
            },
            LinearOp::StoreOutput { src: 3 },
        ]],
        vec![fixture_span()],
    )
    .unwrap();
    let compiled =
        compile_selectable_expression_scalar_program_block(&source, Some(&calls)).unwrap();
    let y = [7.0, 11.0, 2.0];
    let mut output = [f64::NAN];
    compiled.call(&y, &[], 0.0, &mut output).unwrap();
    let before = crate::emit::growth_calls_on_this_thread();
    for _ in 0..1_000 {
        compiled.call(&y, &[], 0.0, &mut output).unwrap();
    }
    assert_eq!(output, [11.0]);
    assert_eq!(
        crate::emit::growth_calls_on_this_thread() - before,
        0,
        "every frame of a warm entry fits the first chunk"
    );
}
