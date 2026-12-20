//! Native typed regions can build a checked assigned payload in their private frame.

use super::*;

const WIDTH: usize = 64;

fn fixture(returns_input: bool) -> (solve::SolvePureCallTable, solve::SolvePureCallSite) {
    let arithmetic = profile();
    let real = solve::SolveScalarType::real(arithmetic);
    let tensor = solve::SolveValueType::tensor(real, vec![WIDTH as u32]).unwrap();
    let scalar = solve::SolveValueType::scalar(real);
    let mut table = solve::SolvePureCallTable::builder(arithmetic);
    let producer = table
        .add_owner(
            identity(5101),
            vec![tensor.clone()],
            vec![solve::SolvePureCallOutput::result(tensor.clone())],
            span(5101),
            |builder, inputs, outputs| {
                let input = builder.load(inputs[0], span(5102))?;
                let result = if returns_input {
                    input
                } else {
                    builder.unary(solve::SolveUnaryOperator::Negate, input, span(5103))?
                };
                builder.store(outputs[0], result, span(5104))
            },
        )
        .unwrap();
    let root = table
        .add_owner(
            identity(5105),
            vec![tensor.clone(), scalar],
            vec![
                solve::SolvePureCallOutput::result(tensor.clone()),
                solve::SolvePureCallOutput::assertion_predicate(),
            ],
            span(5105),
            |builder, inputs, outputs| {
                let input = builder.load(inputs[0], span(5106))?;
                let check = builder.load(inputs[1], span(5107))?;
                let zero =
                    builder.constant(solve::SolveValue::real(arithmetic, 0.0), span(5108))?;
                let selected = builder.compare(
                    solve::SolveCompareOperator::Greater,
                    check,
                    zero,
                    span(5109),
                )?;
                let (_, states) = builder.conditional_assigned(
                    selected,
                    (&[input, check], &[]),
                    (vec![], vec![tensor]),
                    span(5110),
                    |arm, inputs, _, _| {
                        let input = arm.load(inputs[0], span(5111))?;
                        let result = arm.emit_call(producer, &[input], span(5112))?;
                        let state =
                            arm.present_assigned_state(result.registers()[0], span(5113))?;
                        arm.store_assigned_state(0, state, span(5114))?;
                        let check = arm.load(inputs[1], span(5115))?;
                        arm.convert(
                            solve::SolveConversionOperator::RealToIntegerTowardZero,
                            check,
                            span(5116),
                        )?;
                        Ok(())
                    },
                    |arm, inputs, _, _| {
                        let input = arm.load(inputs[0], span(5117))?;
                        let state = arm.present_assigned_state(input, span(5118))?;
                        arm.store_assigned_state(0, state, span(5119))
                    },
                )?;
                let assertion = builder.assertion_output(1, span(5120))?;
                let value = builder.require_assigned_state(assertion, states[0], span(5121))?;
                builder.store(outputs[0], value, span(5122))?;
                let yes = builder.constant(solve::SolveValue::boolean(true), span(5123))?;
                builder.store(outputs[1], yes, span(5124))
            },
        )
        .unwrap();
    let site = table.call_site(root).unwrap();
    (table.finish(), site)
}

fn wasm_schedule(
    site: solve::SolvePureCallSite,
) -> (solve::NativeRefreshAssignmentSchedule, solve::VarLayout) {
    let width = WIDTH as u32;
    let command = 2 * width;
    let result = command + 1;
    let residual = result + width + 1;
    let programs = solve::ScalarProgramBlock::with_program_spans(
        vec![vec![
            solve::LinearOp::TensorLoad {
                dst_start: 0,
                input: solve::TensorInputKind::Y,
                input_start: 0,
                count: WIDTH,
                seed_start: None,
                lanes: 1,
            },
            solve::LinearOp::TensorLoad {
                dst_start: width,
                input: solve::TensorInputKind::P,
                input_start: 0,
                count: WIDTH,
                seed_start: None,
                lanes: 1,
            },
            solve::LinearOp::LoadP {
                dst: command,
                index: WIDTH,
            },
            solve::LinearOp::PureCall {
                dst_start: result,
                input_starts: vec![width, command].into(),
                site,
            },
            solve::LinearOp::TensorBinary {
                dst_start: residual,
                op: solve::BinaryOp::Sub,
                lhs_start: 0,
                rhs_start: result,
                count: WIDTH,
                lhs_stride: 1,
                rhs_stride: 1,
                lanes: 1,
            },
            solve::LinearOp::StoreOutputRange {
                start: residual,
                count: WIDTH,
                stride: 1,
            },
        ]],
        vec![span(5125)],
    )
    .unwrap();
    let layout = solve::VarLayout::from_parts(Default::default(), WIDTH, WIDTH + 1);
    let targets = (0..WIDTH)
        .map(|index| Some(solve::scalar_slot_y(index)))
        .collect::<Vec<_>>();
    let owners = solve::NativeRefreshAssignmentSchedule::from_continuous_block(
        &solve::ComputeBlock::from_scalar_program_block(programs),
        &targets,
        &layout,
    )
    .unwrap();
    (owners, layout)
}

#[test]
fn assigned_payload_call_preserves_borrowed_results_late_faults_and_recovery() {
    for returns_input in [false, true] {
        let (table, site) = fixture(returns_input);
        let (schedule, layout) = wasm_schedule(site);
        let compiled =
            compile_native_assignment_schedule_with_calls_wasm(&schedule, &layout, &table).unwrap();
        let assigned_arm = compiled
            .scratch_report()
            .owners
            .iter()
            .find(|owner| owner.provenance == span(5105))
            .unwrap()
            .frame
            .regions
            .iter()
            .find(|region| region.role == "then")
            .unwrap();
        assert_eq!(
            assigned_arm.frame.largest_register_bytes >= WIDTH as u32 * 8,
            returns_input,
            "only a producer that builds into its result buffer can reuse the assigned payload"
        );
        let mut runner = ProgramRunner::new(&compiled, &layout);
        let mut inputs = (1..=WIDTH).map(|i| i as f64).collect::<Vec<_>>();
        let original = inputs.clone();
        let result = if returns_input {
            original.clone()
        } else {
            original.iter().map(|x| -x).collect()
        };
        inputs.push(2.0);
        assert_eq!(runner.run(&inputs), (0, result.clone()));
        inputs[WIDTH] = 1e25;
        let (status, actual, parameters) = runner.run_carried(&inputs);
        let fault = compiled
            .faults()
            .iter()
            .find(|fault| fault.status == status as u32)
            .expect("the conversion after the private tensor store must fail");
        assert_eq!(fault.provenance, span(5116));
        assert_eq!(fault.kind, TypedCallFaultKind::IntegerConversion);
        assert_eq!(actual, vec![0xa5; WIDTH * 8]);
        assert_eq!(parameters, inputs);
        inputs[WIDTH] = -1.0;
        assert_eq!(runner.run(&inputs), (0, original));
        inputs[WIDTH] = 2.0;
        assert_eq!(runner.run(&inputs), (0, result));
    }
}

#[test]
fn cranelift_assigned_payload_call_omits_only_the_certified_tensor_copy() {
    use rumoca_eval_solve::PureCallInvocation;
    use rumoca_exec_cranelift::{CompileError, NativeSourceFault, record_expansion_report};

    for returns_input in [false, true] {
        let (table, site) = fixture(returns_input);
        let (native, expansion) =
            record_expansion_report(|| rumoca_exec_cranelift::compile_pure_call_table(&table));
        let native = native.unwrap();
        let invocation = PureCallInvocation::Primal(&site);
        assert!(native.executes(invocation));
        assert!(expansion.complete);
        for (span, payload_copied) in [(span(5114), false), (span(5119), true)] {
            let mut stores = expansion
                .entries
                .iter()
                .filter(|entry| entry.phase == "definition" && entry.span == Some(span))
                .peekable();
            assert!(stores.peek().is_some(), "missing native store at {span:?}");
            assert!(stores.all(|entry| {
                entry.copies.iter().any(|copy| copy.cells == WIDTH as u64) == payload_copied
            }));
        }

        let original = (1..=WIDTH).map(|i| i as f64).collect::<Vec<_>>();
        let result = if returns_input {
            original.clone()
        } else {
            original.iter().map(|value| -value).collect()
        };
        let mut input = original.clone();
        input.push(0.0);
        let mut output = vec![0.0; WIDTH + 1];
        let (mut input_cells, mut output_cells) = (Vec::new(), Vec::new());
        let marker = -93.0;
        for (control, expected) in [(2.0, Some(&result)), (1e25, None), (-1.0, Some(&original))] {
            input[WIDTH] = control;
            output.fill(marker);
            let status = native.call_scalar_payload(
                invocation,
                &input,
                &mut output,
                &mut input_cells,
                &mut output_cells,
            );
            if let Some(expected) = expected {
                status.unwrap();
                assert_eq!(&output[..WIDTH], expected);
                assert_eq!(output[WIDTH], 1.0);
            } else {
                assert!(matches!(
                    status,
                    Err(CompileError::SourceOperation {
                        kind: NativeSourceFault::IntegerConversion,
                        span: Some(provenance),
                        ..
                    }) if provenance == span(5116)
                ));
                assert_eq!(output, vec![marker; WIDTH + 1]);
            }
        }
    }
}
