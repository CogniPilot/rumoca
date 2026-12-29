use std::sync::Arc;

use super::{RegisterVersionInventory, RegisterVersionView};
use crate::{FunctionConditionalProgram, LinearOp, RegisterVersionProgram, TensorInputKind};

fn versions_of(view: RegisterVersionView<char>) -> Vec<(usize, usize, char, usize)> {
    view.pieces
        .into_iter()
        .map(|(lo, hi, p)| (lo, hi, *p.family, p.offset))
        .collect()
}

#[test]
fn source_versions_survive_a_split_after_a_replacement_and_a_gap() {
    let mut versions = RegisterVersionInventory::default();
    for (start, count, owner) in [(0, 1, 'a'), (1, 6, 'b'), (8, 2, 'c'), (1, 6, 'd')] {
        versions.install(start, count, Arc::new(owner));
    }
    let before = versions.strided_view(1, 3, 4, 1).unwrap();
    assert!(versions.view(0, 10).is_none());
    assert_eq!(versions.first_missing(0, 10), 7);
    versions.install(4, 5, Arc::new('e'));
    assert_eq!(versions_of(before), [(0, 6, 'd', 0), (7, 9, 'c', 0)]);
    let after = versions.view(0, 10).unwrap();
    assert_eq!(
        versions_of(after),
        [
            (0, 1, 'a', 0),
            (1, 4, 'd', 0),
            (4, 9, 'e', 0),
            (9, 10, 'c', 1)
        ]
    );
}

#[test]
fn monotone_tensor_patches_keep_the_unmodified_tail_compact() {
    let mut versions = RegisterVersionInventory::default();
    let extent = 1_000_000_000;
    versions.install(0, extent, Arc::new('a'));
    for start in [0, 1, 3, 2049] {
        assert!(versions.install(start, 1, Arc::new('b')));
        assert_eq!(versions.at(start), Some((&'b', 0)));
        assert_eq!(versions.at(start + 1), Some((&'a', start as usize + 1)));
    }
    assert_eq!(versions.iter_from(0).count(), 7);
    assert_eq!(versions.at(999_999_999), Some((&'a', extent - 1)));
    assert!(versions.at(1_000_000_000).is_none());
}

#[test]
fn interval_updates_agree_with_individual_writes() {
    let mut versions = RegisterVersionInventory::default();
    let mut cells = [None; 32];
    for operation in 0..128 {
        let start = (operation * 13) % cells.len();
        let count = (operation % 9).min(cells.len() - start);
        let destination = &mut cells[start..start + count];
        assert_eq!(
            versions.install(start as u32, count, Arc::new(operation)),
            destination.iter().any(Option::is_some)
        );
        for (offset, cell) in destination.iter_mut().enumerate() {
            *cell = Some((operation, offset));
        }
        for (index, expected) in cells.iter().enumerate() {
            let actual = versions
                .view(index as u32, 1)
                .map(|view| (*view.pieces[0].2.family, view.pieces[0].2.offset));
            assert_eq!(&actual, expected, "operation {operation}, register {index}");
        }
    }
}

#[test]
fn a_sparse_last_register_needs_only_one_piece() {
    let mut versions = RegisterVersionInventory::default();
    versions.install(u32::MAX - 3, 4, Arc::new(1));
    let original = versions.view(u32::MAX, 1).unwrap();
    assert_eq!(original.pieces[0].2.offset, 3);
    assert!(versions.view(u32::MAX, 2).is_none());
    versions.install(2, 3, Arc::new(2));
    versions.install(u32::MAX - 1, 2, Arc::new(3));
    let updated = versions.view(u32::MAX - 3, 4).unwrap();
    assert_eq!(updated.pieces.len(), 2);
    assert_eq!(*updated.pieces[0].2.family, 1);
    assert_eq!(*updated.pieces[1].2.family, 3);
    assert_eq!(versions.first_missing(2, 4), 5);
}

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
