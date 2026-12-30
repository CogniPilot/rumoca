use super::*;
use cranelift_codegen::ir::Opcode;

fn row_samples(width: u32, select: bool) -> solve::SolvePureCallTable {
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()));
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![tensor(vec![width])],
            vec![solve::SolvePureCallOutput::result(tensor(vec![4]))],
            at(),
            |b, inputs, outputs| {
                let vector = b.load(inputs[0], at())?;
                let mapped = b.map(
                    axis(4),
                    &[vector],
                    real,
                    at(),
                    |r, captures, binders, out| sample(r, captures[0], binders[0], out, select),
                )?;
                b.store(outputs[0], mapped, at())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn sample<'p>(
    r: &mut solve::TypedProgramBuilder<'p>,
    x: solve::ProgramSlot<'p>,
    index: solve::ProgramSlot<'p>,
    out: solve::ProgramSlot<'p>,
    select: bool,
) -> Result<(), solve::SolveProgramConstructionError> {
    let x = r.load(x, at())?;
    let i = r.load(index, at())?;
    let two = r.constant(solve::SolveValue::integer(profile(), 2).unwrap(), at())?;
    let pos = r.binary(solve::SolveBinaryOperator::Multiply, i, two, at())?;
    let y = if select {
        let default = r.constant(solve::SolveValue::real(profile(), -1.0), at())?;
        r.select_element(x, &[pos], default, at())?
    } else {
        r.project_element_dynamic(x, &[pos], at())?
    };
    r.store(out, y, at())
}

fn exits_and_products(table: &solve::SolvePureCallTable) -> (usize, usize) {
    let mut compiler = TableCompiler::new(
        0,
        table,
        Emission::Define,
        &NativeOwnerSupport::all_native(table),
    )
    .unwrap();
    compiler.lower_primal(table, &table.owners()[0]).unwrap();
    let f = compiler.module.queued_body(compiler.functions[0].unwrap());
    let mut exits = 0;
    let mut products = 0;
    for inst in f.layout.blocks().flat_map(|b| f.layout.block_insts(b)) {
        match f.dfg.insts[inst].opcode() {
            Opcode::Return => exits += 1,
            Opcode::SmulOverflow => products += 1,
            _ => {}
        }
    }
    (exits, products)
}

#[test]
fn entered_map_distinguishes_a_bounded_index_from_an_unproven_last_point() {
    let full = row_samples(8, false);
    let short = row_samples(7, false);
    let fallback = row_samples(7, true);
    let input = [1., 2., 3., 4., 5., 6., 7., 8.];
    assert_eq!(check(&full, &input), [2., 4., 6., 8.]);
    assert_eq!(check(&fallback, &input[..7]), [2., 4., 6., -1.]);
    let compiled = CompiledPureCallTable::compile(&short).unwrap();
    let error = compiled
        .call_cells(
            PureCallInvocation::Primal(&short.owners()[0].call_site()),
            &input[..7].iter().map(|v| v.to_bits()).collect::<Vec<_>>(),
            &mut [0; 4],
        )
        .unwrap_err();
    assert!(
        matches!(error, CompileError::SourceOperation {
        kind: crate::NativeSourceFault::TensorIndex, span: Some(span), ref message,
    } if span == at() && message.contains("index 8 is outside 1..=7")),
        "{error:?}"
    );
    let (plain, _) = exits_and_products(&fallback);
    assert_eq!(exits_and_products(&full), (plain, 0));
    assert_eq!(exits_and_products(&short), (plain + 1, 0));
}
