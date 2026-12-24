//! The pure-call input ranges a renderer may pass where their values are.

use super::*;
use crate::{
    SolveArithmeticProfile, SolveIntegerDomain, SolvePureCallIdentity, SolvePureCallOutput,
    SolvePureCallSite, SolvePureCallTable, SolveRealFormat, SolveScalarType, SolveValueType,
};
use rumoca_core::{SourceId, Span};

fn span() -> Span {
    Span::from_offsets(SourceId::from_source_name("PassedInputs.mo"), 0, 1)
}

/// A pure call of two vectors of three reals returning the first, whose
/// site carries a directional form (inputs: primal, tangent, primal, tangent).
fn site(guarded: bool) -> SolvePureCallSite {
    let profile =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
    let vector = SolveValueType::tensor(SolveScalarType::real(profile), vec![3]).unwrap();
    let table = SolvePureCallTable::construct(profile, |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![vector.clone(), vector.clone()],
            vec![SolvePureCallOutput::result(vector)],
            span(),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], span())?;
                if guarded {
                    builder.check_finite(value, crate::SolveFiniteCheck::Derivative, span())?;
                }
                builder.store(outputs[0], value, span())
            },
        )?;
        Ok(())
    })
    .expect("a passthrough owner constructs");
    table.owners()[0].call_site()
}

fn parameters(dst_start: Reg, input_start: usize) -> LinearOp {
    LinearOp::TensorLoad {
        dst_start,
        input: TensorInputKind::P,
        input_start,
        count: 3,
        seed_start: None,
        lanes: 1,
    }
}

fn call(input_starts: &[Reg]) -> LinearOp {
    LinearOp::PureCall {
        dst_start: 20,
        input_starts: input_starts.into(),
        site: site(false),
    }
}

#[test]
fn a_parameter_table_only_the_call_reads_is_passed_in_place() {
    let program = [
        parameters(0, 10),
        parameters(3, 40),
        call(&[0, 3]),
        LinearOp::StoreOutput { src: 20 },
    ];
    assert_eq!(
        passed_pure_call_inputs(&program),
        vec![
            PassedCallInput {
                call: 2,
                input: 0,
                count: 3,
                source: PassedCallInputSource::Parameters { start: 10 },
                definitions: 0..1,
            },
            PassedCallInput {
                call: 2,
                input: 1,
                count: 3,
                source: PassedCallInputSource::Parameters { start: 40 },
                definitions: 1..2,
            },
        ]
    );
}

#[test]
fn scalarized_parameter_tables_pass_as_one_range() {
    let mut program = vec![
        LinearOp::LoadP { dst: 0, index: 10 },
        LinearOp::LoadP { dst: 1, index: 11 },
        LinearOp::LoadP { dst: 2, index: 12 },
        parameters(3, 40),
        call(&[0, 3]),
        LinearOp::StoreOutput { src: 20 },
    ];
    assert_eq!(
        passed_pure_call_inputs(&program)[0],
        PassedCallInput {
            call: 4,
            input: 0,
            count: 3,
            source: PassedCallInputSource::Parameters { start: 10 },
            definitions: 0..3,
        }
    );

    program.insert(4, LinearOp::Move { dst: 8, src: 1 });
    assert!(
        passed_pure_call_inputs(&program)
            .iter()
            .all(|input| input.input != 0)
    );
    program.remove(4);
    program[1] = LinearOp::LoadP { dst: 1, index: 12 };
    assert!(
        passed_pure_call_inputs(&program)
            .iter()
            .all(|input| input.input != 0)
    );
    program[1] = LinearOp::LoadP { dst: 1, index: 11 };
    program.insert(4, LinearOp::Const { dst: 1, value: 0.0 });
    assert!(
        passed_pure_call_inputs(&program)
            .iter()
            .all(|input| input.input != 0)
    );
}

#[test]
fn scalarized_coordinate_tables_borrow_only_the_stable_entry_values() {
    let mut program = vec![
        LinearOp::LoadY { dst: 0, index: 10 },
        LinearOp::LoadY { dst: 1, index: 11 },
        LinearOp::LoadY { dst: 2, index: 12 },
        parameters(3, 40),
        call(&[0, 3]),
    ];
    assert_eq!(
        passed_pure_call_inputs(&program)[0].source,
        PassedCallInputSource::Coordinates { start: 10 }
    );
    program.insert(4, LinearOp::StoreOutput { src: 3 });
    assert!(
        passed_pure_call_inputs(&program)
            .iter()
            .all(|input| input.input != 0)
    );
}

#[test]
fn a_table_read_elsewhere_or_loaded_otherwise_keeps_its_registers() {
    // Read again after the call, read by a move before it, loaded from the
    // coordinate across a store, or loaded with a gap in the source range.
    let read_after = [
        parameters(0, 10),
        parameters(3, 40),
        call(&[0, 3]),
        LinearOp::StoreOutput { src: 1 },
    ];
    let read_before = [
        parameters(0, 10),
        LinearOp::Move { dst: 9, src: 2 },
        parameters(3, 40),
        call(&[0, 3]),
        LinearOp::StoreOutput { src: 9 },
    ];
    let coordinate = [
        LinearOp::TensorLoad {
            dst_start: 0,
            input: TensorInputKind::Y,
            input_start: 10,
            count: 3,
            seed_start: None,
            lanes: 1,
        },
        LinearOp::Const { dst: 9, value: 2.0 },
        LinearOp::StoreOutput { src: 9 },
        parameters(3, 40),
        call(&[0, 3]),
        LinearOp::StoreOutput { src: 20 },
    ];
    let scalar_loads = [
        LinearOp::LoadP { dst: 0, index: 10 },
        LinearOp::LoadP { dst: 1, index: 11 },
        LinearOp::LoadP { dst: 2, index: 13 },
        parameters(3, 40),
        call(&[0, 3]),
        LinearOp::StoreOutput { src: 20 },
    ];
    for (name, program) in [
        ("read after", &read_after[..]),
        ("read before", &read_before[..]),
        ("coordinate", &coordinate[..]),
        ("scalar loads", &scalar_loads[..]),
    ] {
        let passed = passed_pure_call_inputs(program);
        assert!(
            passed.iter().all(|input| input.input == 1),
            "{name}: only the second table is passed: {passed:?}"
        );
        assert_eq!(passed.len(), 1, "{name}: {passed:?}");
    }
}

#[test]
fn coordinates_can_be_borrowed_only_for_an_unobservable_call_at_entry() {
    let mut coordinate = parameters(0, 33);
    if let LinearOp::TensorLoad { input, .. } = &mut coordinate {
        *input = TensorInputKind::Y;
    }
    let mut program = vec![coordinate, parameters(3, 40), call(&[0, 3])];
    let first_source = |program: &[LinearOp]| {
        passed_pure_call_inputs(program)
            .into_iter()
            .find(|argument| argument.input == 0)
            .map(|argument| argument.source)
    };
    assert_eq!(
        first_source(&program),
        Some(PassedCallInputSource::Coordinates { start: 33 })
    );
    program[2] = LinearOp::PureCall {
        dst_start: 20,
        input_starts: vec![0, 3].into(),
        site: site(true),
    };
    assert_eq!(first_source(&program), None);
    program[2] = call(&[0, 3]);
    program.splice(
        0..0,
        [
            LinearOp::Const { dst: 9, value: 1.0 },
            LinearOp::StoreOutput { src: 9 },
        ],
    );
    assert_eq!(first_source(&program), None);
}

#[test]
fn a_zero_tangent_of_a_directional_call_is_passed_as_zeros() {
    let directional = site(false)
        .directional()
        .expect("a directional form")
        .clone();
    let program = |zero: f64| {
        vec![
            parameters(0, 10),
            LinearOp::Const {
                dst: 9,
                value: zero,
            },
            LinearOp::TensorFill {
                dst_start: 3,
                value_start: 9,
                count: 3,
                lanes: 1,
            },
            parameters(10, 40),
            LinearOp::TensorFill {
                dst_start: 13,
                value_start: 9,
                count: 3,
                lanes: 1,
            },
            LinearOp::PureCallDirectional {
                dst_start: 20,
                input_starts: vec![0, 3, 10, 13].into(),
                site: directional.clone(),
            },
            LinearOp::StoreOutput { src: 20 },
        ]
    };
    let passed = passed_pure_call_inputs(&program(0.0));
    let sources: Vec<_> = passed
        .iter()
        .map(|input| (input.input, input.source))
        .collect();
    assert_eq!(
        sources,
        vec![
            (0, PassedCallInputSource::Parameters { start: 10 }),
            (1, PassedCallInputSource::Zeros),
            (2, PassedCallInputSource::Parameters { start: 40 }),
            (3, PassedCallInputSource::Zeros),
        ]
    );
    // A negative zero is not the table of positive zeros.
    let passed = passed_pure_call_inputs(&program(-0.0));
    assert!(
        passed
            .iter()
            .all(|input| input.source != PassedCallInputSource::Zeros),
        "{passed:?}"
    );
}

fn constant(dst: Reg, value: f64) -> LinearOp {
    LinearOp::Const { dst, value }
}

#[test]
fn literal_registers_only_the_call_reads_are_passed_as_a_table() {
    let program = [
        constant(0, 1.5),
        constant(1, -0.0),
        constant(2, f64::INFINITY),
        parameters(3, 40),
        call(&[0, 3]),
        LinearOp::StoreOutput { src: 20 },
    ];
    let passed = passed_constant_call_inputs(&program);
    assert_eq!(passed.len(), 1);
    assert_eq!((passed[0].call, passed[0].input), (4, 0));
    assert_eq!(passed[0].definitions, vec![0, 1, 2]);
    let bits: Vec<_> = passed[0]
        .values
        .iter()
        .map(|value| value.to_bits())
        .collect();
    assert_eq!(
        bits,
        vec![
            1.5f64.to_bits(),
            (-0.0f64).to_bits(),
            f64::INFINITY.to_bits()
        ]
    );
}

#[test]
fn a_literal_range_read_elsewhere_or_partly_computed_stays_in_registers() {
    let read_elsewhere = [
        constant(0, 1.0),
        constant(1, 2.0),
        constant(2, 3.0),
        LinearOp::StoreOutput { src: 1 },
        parameters(3, 40),
        call(&[0, 3]),
    ];
    assert!(passed_constant_call_inputs(&read_elsewhere).is_empty());
    let computed = [
        constant(0, 1.0),
        constant(1, 2.0),
        LinearOp::Move { dst: 2, src: 1 },
        parameters(3, 40),
        call(&[0, 3]),
    ];
    assert!(passed_constant_call_inputs(&computed).is_empty());
}

#[test]
fn a_literal_overwritten_before_the_call_uses_its_last_definition() {
    let program = [
        constant(0, 9.0),
        constant(0, 1.0),
        constant(1, 2.0),
        constant(2, 3.0),
        parameters(3, 40),
        call(&[0, 3]),
    ];
    let passed = passed_constant_call_inputs(&program);
    assert_eq!(passed.len(), 1);
    assert_eq!(passed[0].definitions, vec![1, 2, 3]);
    assert_eq!(passed[0].values, vec![1.0, 2.0, 3.0]);
}

#[test]
fn a_passed_input_and_its_load_own_no_register_when_packed() {
    let program = [
        parameters(0, 10),
        parameters(3, 40),
        LinearOp::LoadY { dst: 6, index: 0 },
        call(&[0, 3]),
        LinearOp::Binary {
            dst: 23,
            op: crate::BinaryOp::Add,
            lhs: 20,
            rhs: 6,
        },
        LinearOp::StoreOutput { src: 23 },
    ];
    let passed = passed_pure_call_inputs(&program);
    assert_eq!(passed.len(), 2, "{passed:?}");
    let issued = crate::RegisterPackingRequest::new(&program).unwrap();
    assert_eq!(issued.issued_extent(), 24);
    let request = crate::RegisterPackingRequest::passing(&program, &passed).unwrap();
    // The coordinate, the call result and the sum: [6], [20, 23), [23].
    assert_eq!(request.lifetimes().len(), 3);
    assert_eq!(request.issued_extent(), 24);
    let (bases, extent) = crate::workspace_ranges::fixture_first_fit(request.lifetimes());
    assert_eq!(extent, 5);
    let packed = request.check(&bases, extent).expect("the program narrows");
    // Neither load nor the passed operands are relocated: no emitted
    // operation names them.
    assert_eq!(packed[..2], program[..2]);
    let LinearOp::PureCall {
        dst_start,
        input_starts,
        ..
    } = &packed[3]
    else {
        panic!("{:?}", packed[3]);
    };
    assert_eq!(&input_starts[..], &[0, 3]);
    assert!((*dst_start as usize) + 3 <= extent);
    for op in &packed[4..] {
        let reads = op_read_registers(op).unwrap();
        assert!(
            reads
                .iter()
                .chain(op.dst_register().as_ref())
                .all(|&r| (r as usize) < extent)
        );
    }
    // An entry that names no call input is refused.
    let mut stray = passed.clone();
    stray[0].input = 2;
    assert!(crate::RegisterPackingRequest::passing(&program, &stray).is_none());
}
