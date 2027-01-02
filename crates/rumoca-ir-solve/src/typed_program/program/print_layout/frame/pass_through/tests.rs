use crate::{
    SolveArithmeticProfile, SolveProgramConstructionError, SolveScalarType, SolveSlotAccess,
    SolveStorageClass, SolveValue, SolveValueType, TypedProgram,
};
use rumoca_core::{SourceId, Span};

const PROFILE: SolveArithmeticProfile = SolveArithmeticProfile::BINARY64;

fn span() -> Span {
    Span::from_offsets(SourceId::from_source_name("pass_through.alg"), 1, 2)
}

fn boolean() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::Boolean)
}

#[test]
fn unchanged_captures_name_their_root_and_only_repeated_stores_drop() {
    let program = TypedProgram::construct(PROFILE, |b| {
        let out = b.declare_slot(
            boolean(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(),
        )?;
        let first = b.constant(SolveValue::boolean(true), span())?;
        let second = b.constant(SolveValue::boolean(false), span())?;
        b.store(out, first, span())?;
        let mut current = first;
        for _ in 0..2 {
            let results = b.conditional(
                second,
                &[current, second],
                vec![boolean(), boolean()],
                span(),
                |body, inputs, outputs| {
                    let a = body.load(inputs[0], span())?;
                    let b = body.load(inputs[1], span())?;
                    body.store(outputs[1], b, span())?;
                    body.store(outputs[0], a, span())
                },
                |body, inputs, outputs| {
                    let a = body.load(inputs[0], span())?;
                    body.store(outputs[0], a, span())?;
                    body.store(outputs[1], a, span())
                },
            )?;
            current = results[0];
            b.store(out, current, span())?;
        }
        b.store(out, second, span())?;
        b.store(out, first, span())?;
        b.store(out, first, span())
    })
    .unwrap();
    let frame = program.frame_layout().unwrap();
    let owner = frame.programs().last().unwrap();
    assert_eq!(owner.pass_of(), &[None, None, Some(0), None, Some(0), None]);
    assert_eq!(owner.pass_through_stores(), &[(3, 3, 1), (5, 3, 1)]);
    assert_eq!(owner.redundant_stores(), &[4, 6, 9]);
}

#[test]
fn aggregate_and_widened_integer_loads_keep_both_stores() {
    for ty in [
        SolveValueType::tensor(SolveScalarType::real(PROFILE), vec![3]).unwrap(),
        SolveValueType::scalar(SolveScalarType::integer(PROFILE)),
    ] {
        let program = TypedProgram::construct(PROFILE, |b| {
            let input = b.declare_slot(
                ty.clone(),
                SolveStorageClass::Input,
                SolveSlotAccess::ReadOnly,
                span(),
            )?;
            let capture = b.load(input, span())?;
            let condition = b.constant(SolveValue::boolean(true), span())?;
            b.conditional(
                condition,
                &[capture],
                vec![ty],
                span(),
                |region, inputs, outputs| {
                    let x = region.load(inputs[0], span())?;
                    region.store(outputs[0], x, span())
                },
                |region, inputs, outputs| {
                    let x = region.load(inputs[0], span())?;
                    region.store(outputs[0], x, span())
                },
            )?;
            Ok(())
        })
        .unwrap();
        let frame = program.frame_layout().unwrap();
        let owner = frame.programs().last().unwrap();
        assert_eq!(owner.pass_of(), &[None; 3]);
        assert!(owner.pass_through_stores().is_empty());
    }
}

fn with_extra_output_access(load: bool) -> Result<TypedProgram, SolveProgramConstructionError> {
    TypedProgram::construct(PROFILE, |b| {
        let x = b.constant(SolveValue::boolean(true), span())?;
        b.conditional(
            x,
            &[x],
            vec![boolean()],
            span(),
            |body, inputs, outputs| {
                let a = body.load(inputs[0], span())?;
                body.store(outputs[0], a, span())?;
                if load {
                    body.load(outputs[0], span())?;
                } else {
                    body.store(outputs[0], a, span())?;
                }
                Ok(())
            },
            |body, inputs, outputs| {
                let a = body.load(inputs[0], span())?;
                body.store(outputs[0], a, span())
            },
        )?;
        Ok(())
    })
}

#[test]
fn region_construction_rejects_extra_accesses_to_the_output() {
    for load in [true, false] {
        assert!(matches!(
            with_extra_output_access(load),
            Err(SolveProgramConstructionError::InvalidRegion { .. })
        ));
    }
}
