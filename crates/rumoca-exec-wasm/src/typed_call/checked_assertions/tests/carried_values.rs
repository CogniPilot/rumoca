//! A fold's carried value that nothing reads after the loop is still read by
//! the loop itself, from pass to pass, so it keeps its cell.
use super::*;

/// `a` and `s` are carried through four passes: each pass reads both, squares
/// `a` and adds it to `s`. After the loop only `s` is read. This is the shape
/// of a tangent program, where the primal is carried only to feed the tangent.
fn carried_pair_table() -> solve::SolvePureCallTable {
    let p = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(p));
    let mut table = solve::SolvePureCallTable::builder(p);
    table
        .add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(701).unwrap()),
            vec![real.clone()],
            vec![solve::SolvePureCallOutput::result(real)],
            span(1),
            |b, input, out| {
                let a = b.load(input[0], span(2))?;
                let s = b.constant(solve::SolveValue::real(p, 0.0), span(3))?;
                let result = b.fold(
                    rumoca_core::StructuredIndexDomain {
                        binders: vec![rumoca_core::StructuredIndexBinder {
                            provenance: rumoca_core::IndexBinderProvenance::Generated,
                            id: 0,
                            display_name: "i".into(),
                            lower: 1,
                            upper: 4,
                            step: 1,
                        }],
                    },
                    &[a, s],
                    &[],
                    span(4),
                    |r, carried, _, _, outputs| {
                        let a = r.load(carried[0], span(5))?;
                        let s = r.load(carried[1], span(6))?;
                        let squared =
                            r.binary(solve::SolveBinaryOperator::Multiply, a, a, span(7))?;
                        let sum = r.binary(solve::SolveBinaryOperator::Add, s, a, span(8))?;
                        r.store(outputs[0], squared, span(9))?;
                        r.store(outputs[1], sum, span(10))
                    },
                )?;
                b.store(out[0], result[1], span(11))
            },
        )
        .unwrap();
    table.finish()
}

#[test]
fn a_carried_value_only_the_loop_reads_keeps_its_cell() {
    let table = carried_pair_table();
    let site = table.owners()[0].call_site();
    let source = solve::ScalarProgramBlock::with_program_spans(
        vec![vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::PureCall {
                dst_start: 1,
                input_starts: vec![0].into(),
                site,
            },
            solve::LinearOp::StoreOutput { src: 1 },
        ]],
        vec![span(20)],
    )
    .unwrap();
    let layout = solve::VarLayout::from_parts(Default::default(), 1, 0);
    let code = crate::compile_private_program_wasm(&source, &layout, &table)
        .expect("a fold lowers whichever of its carried values are read afterwards");
    let mut scratch = vec![0.0; code.scratch_bytes() as usize / 8];
    code.call(&[2.0], &[], 0.0, &mut scratch).unwrap();
    // a: 2, 4, 16, 256; s adds each a before it is squared: 2 + 4 + 16 + 256.
    assert_eq!(scratch[0], 278.0);
}
