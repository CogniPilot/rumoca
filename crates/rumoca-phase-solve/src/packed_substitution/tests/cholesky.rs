use super::*;

fn diagonal_body<'p>(
    b: &mut TypedProgramBuilder<'p>,
    inputs: &[rumoca_ir_solve::ProgramSlot<'p>],
    outputs: &[rumoca_ir_solve::ProgramSlot<'p>],
    quotient: bool,
    at: Span,
) -> Result<(), SolveProgramConstructionError> {
    let matrix = b.load(inputs[0], at)?;
    let rhs = b.load(inputs[1], at)?;
    let diagonal = b.project_element(matrix, vec![0, 0], at)?;
    let rhs = b.project_element(rhs, vec![0], at)?;
    let one = b.constant(SolveValue::real(PROFILE, 1.0), at)?;
    let inverse = b.binary(Binary::Divide, one, diagonal, at)?;
    let forward = if quotient {
        b.binary(Binary::Divide, rhs, diagonal, at)?
    } else {
        b.binary(Binary::Multiply, rhs, inverse, at)?
    };
    let solved = b.binary(Binary::Multiply, forward, inverse, at)?;
    let solved = b.construct_aggregate(&[solved], vec![1], at)?;
    b.store(outputs[0], solved, at)
}

#[test]
fn blocked_cholesky_requires_reciprocal_multiplication_in_both_sweeps() {
    let at = Span::from_offsets(SourceId::from_source_name("diagonalCholesky"), 1, 10);
    let real = SolveScalarType::real(PROFILE);
    let matrix = SolveValueType::tensor(real, vec![1, 1]).unwrap();
    let vector = SolveValueType::tensor(real, vec![1]).unwrap();
    for quotient in [false, true] {
        let table = SolvePureCallTable::construct(PROFILE, |table| {
            table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
                vec![matrix.clone(), vector.clone()],
                vec![SolvePureCallOutput::result(vector.clone())],
                at,
                |b, inputs, outputs| diagonal_body(b, inputs, outputs, quotient, at),
            )?;
            Ok(())
        })
        .unwrap();
        let proof = BlockedCholeskySolve::prove(&table, table.owners()[0].id());
        assert_eq!(proof.is_ok(), !quotient);
    }
}
