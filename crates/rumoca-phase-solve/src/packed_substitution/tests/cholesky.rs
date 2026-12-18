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
    use rumoca_ir_solve::{SolvePureCallProvenance, SolveTargetProfile};

    let at = Span::from_offsets(SourceId::from_source_name("diagonalCholesky"), 1, 10);
    let invocation = Span::from_offsets(at.source, 11, 20);
    let real = SolveScalarType::real(PROFILE);
    let matrix = SolveValueType::tensor(real, vec![1, 1]).unwrap();
    let vector = SolveValueType::tensor(real, vec![1]).unwrap();
    for quotient in [false, true] {
        let table = SolvePureCallTable::construct(PROFILE, |table| {
            let owner = table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
                vec![matrix.clone(), vector.clone()],
                vec![SolvePureCallOutput::result(vector.clone())],
                SolvePureCallProvenance::declared(at, at),
                |b, inputs, outputs| diagonal_body(b, inputs, outputs, quotient, at),
            )?;
            table.add_invocation_of(
                &table.call_site(owner).unwrap(),
                SolvePureCallIdentity::issued(NonZeroU64::new(2).unwrap()),
                invocation,
            )?;
            Ok(())
        })
        .unwrap();
        let paths = prepare_packed_call_paths(
            &table,
            &Default::default(),
            &Default::default(),
            Some(&SolveTargetProfile::current_dense_host()),
        );
        match (paths.owner_leaf(0), paths.owner_leaf(1)) {
            (Some(original), Some(invocation)) if !quotient => {
                assert!(std::ptr::eq(original, invocation));
            }
            (None, None) if quotient => {}
            _ => panic!("both invocations must share the ordered-body proof result"),
        }
    }
}

#[test]
fn an_accepted_panel_resolves_both_pivot_guards_inside_ordered_terms() {
    let arena = &mut Expressions::new(2_000);
    arena.keep_arithmetic_guards();
    let [first, second, floor]: [Cell; 3] = arena.real_inputs(0, 3).try_into().unwrap();
    let ty = SolveScalarType::real(PROFILE);
    let op = Compare::GreaterEqual;
    let first_ok = arena.compare(ty, op, first, floor).unwrap();
    let second_ok = arena.compare(ty, op, second, floor).unwrap();
    let zero = arena.real(0);
    let guarded_first = arena.select(first_ok, first, zero).unwrap();
    let guarded_second = arena.select(second_ok, second, zero).unwrap();
    let guarded_first = arena.sqrt(guarded_first);
    let guarded_second = arena.sqrt(guarded_second);
    let both = arena
        .real_binary(Binary::Subtract, guarded_first, guarded_second)
        .unwrap();
    let pivot = arena.select(first_ok, second, first).unwrap();
    let panel_ok = arena.compare(ty, op, pivot, floor).unwrap();

    let first = arena.sqrt(first);
    let second = arena.sqrt(second);
    let expected = arena.real_binary(Binary::Subtract, first, second).unwrap();
    assert_eq!(arena.assume(both, panel_ok, true), Some(expected));
    assert_ne!(arena.assume(both, panel_ok, false), Some(expected));
}

#[test]
fn an_older_term_needs_no_work_to_exclude_a_new_guard() {
    let arena = &mut Expressions::new(0);
    arena.keep_arithmetic_guards();
    let [pivot, floor]: [Cell; 2] = arena.real_inputs(0, 2).try_into().unwrap();
    let value = arena.sqrt(pivot);
    let guard = arena
        .compare(
            SolveScalarType::real(PROFILE),
            Compare::GreaterEqual,
            pivot,
            floor,
        )
        .unwrap();
    assert_eq!(arena.assume(value, guard, true), Some(value));
    assert_eq!(arena.assume(value, guard, false), Some(value));
}

#[test]
fn symbolic_rank_subtraction_preserves_the_checked_integer_domain() {
    let arena = &mut Expressions::new(2_000);
    arena.keep_arithmetic_guards();
    let [pivot, floor]: [Cell; 2] = arena.real_inputs(0, 2).try_into().unwrap();
    let guard = arena
        .compare(
            SolveScalarType::real(PROFILE),
            Compare::GreaterEqual,
            pivot,
            floor,
        )
        .unwrap();
    let one = arena.integer(1);
    let zero = arena.integer(0);
    let loss = arena.select(guard, zero, one).unwrap();
    let narrow = rumoca_ir_solve::SolveIntegerDomain::construct(0, 21).unwrap();
    let ty = SolveScalarType::Integer(narrow);

    let remaining = arena.binary(ty, Binary::Subtract, one, loss).unwrap();
    assert_eq!(arena.assume(remaining, guard, true), Some(one));
    assert_eq!(arena.assume(remaining, guard, false), Some(zero));
    assert_eq!(arena.binary(ty, Binary::Subtract, zero, loss), None);
}
