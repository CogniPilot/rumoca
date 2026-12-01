use std::sync::Arc;

use crate::{FunctionConditionalProgram, LinearOp, RegisterVersionProgram, TensorInputKind};

#[test]
fn captured_register_versions_follow_range_pieces_instead_of_tensor_extent() {
    for count in [32_usize, 131_072] {
        let conditional = FunctionConditionalProgram::checked(
            count,
            [1],
            [(
                vec![
                    LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
                    LinearOp::StoreOutput { src: 0 },
                ],
                vec![
                    LinearOp::Const { dst: 0, value: 2.0 },
                    LinearOp::StoreOutput { src: 0 },
                ],
            )],
            vec![
                LinearOp::Const { dst: 0, value: 3.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
        )
        .unwrap();
        let operations = vec![
            LinearOp::TensorLoad {
                dst_start: 0,
                input: TensorInputKind::Y,
                input_start: 0,
                count,
                seed_start: None,
                lanes: 1,
            },
            LinearOp::Move { dst: 0, src: 1 },
            LinearOp::FunctionConditional {
                dst_start: count as u32,
                capture_start: 0,
                program: Arc::new(conditional),
            },
            LinearOp::StoreOutput { src: count as u32 },
        ];
        let plan = RegisterVersionProgram::derive(&operations).unwrap();
        assert!(!plan.single_writer());
        assert_eq!(plan.operations().len(), 4);
        assert_eq!(plan.operations()[2].operands().len(), 2);
        assert_eq!(plan.operations()[2].source(0).unwrap().0, 1);
        assert_eq!(plan.operations()[2].source(count as u32 - 1).unwrap().0, 0);
        assert_eq!(plan.storage_count(), count + 2);
    }
}

fn two_result_call() -> crate::SolvePureCallTable {
    use crate::{
        SolveArithmeticProfile, SolveIntegerDomain, SolvePureCallIdentity, SolvePureCallOutput,
        SolveRealFormat, SolveScalarType, SolveValue, SolveValueType,
    };
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("call-output-reads.mo"),
        1,
        2,
    );
    let profile =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
    let real =
        || SolvePureCallOutput::result(SolveValueType::scalar(SolveScalarType::real(profile)));
    crate::SolvePureCallTable::construct(profile, |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![],
            vec![real(), real()],
            span,
            |body, _, outputs| {
                let value = body.constant(SolveValue::real(profile, 7.0), span)?;
                body.store(outputs[0], value, span)?;
                body.store(outputs[1], value, span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// A read belongs to the operation that produced the register version read:
/// register 0 is overwritten before its store, so only the second result of
/// the call is read. The per-call query and `ScalarCallDemand` agree.
#[test]
fn call_output_reads_follow_register_versions_not_register_numbers() {
    let table = two_result_call();
    let site = table.owners()[0].call_site();
    let program = vec![
        LinearOp::PureCall {
            dst_start: 0,
            input_starts: vec![].into(),
            site: site.clone(),
        },
        LinearOp::Const { dst: 0, value: 2.0 },
        LinearOp::StoreOutput { src: 0 },
        LinearOp::StoreOutput { src: 1 },
    ];
    let versions = RegisterVersionProgram::derive(&program).unwrap();
    assert_eq!(
        versions.call_output_reads(0, 0, site.outputs()),
        [false, true]
    );
    let demand = crate::ScalarCallDemand::in_program(&program);
    assert_eq!(demand[&0].reads, [false, true]);

    let all_read = vec![
        program[0].clone(),
        LinearOp::StoreOutput { src: 0 },
        LinearOp::StoreOutput { src: 1 },
    ];
    let versions = RegisterVersionProgram::derive(&all_read).unwrap();
    assert_eq!(
        versions.call_output_reads(0, 0, site.outputs()),
        [true, true]
    );
    assert!(crate::ScalarCallDemand::in_program(&all_read).is_empty());
}
