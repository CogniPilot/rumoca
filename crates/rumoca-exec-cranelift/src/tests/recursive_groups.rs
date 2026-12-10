use super::*;
use rumoca_ir_solve::{
    SolveArithmeticProfile, SolveBinaryOperator, SolveCompareOperator, SolveIntegerDomain,
    SolvePureCallIdentity, SolvePureCallOutput, SolvePureCallTable, SolveRealFormat,
    SolveRecursionProfile, SolveRecursiveMember, SolveScalarType, SolveValue, SolveValueType,
};

fn arithmetic() -> SolveArithmeticProfile {
    SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL)
}

fn real_type() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(arithmetic()))
}

fn identity(value: u64) -> SolvePureCallIdentity {
    SolvePureCallIdentity::issued(NonZeroU64::new(value).unwrap())
}

/// An ordinary entry owner calling the self-recursive member
/// `f(x) = if x > 0.5 then f(x - 1) + 1 else 0`.
fn count_down_table() -> SolvePureCallTable {
    let span = fixture_span();
    let real = real_type();
    SolvePureCallTable::construct(arithmetic(), |table| {
        let ids = table.add_recursive_group(
            vec![SolveRecursiveMember::new(
                identity(1),
                vec![real.clone()],
                vec![SolvePureCallOutput::result(real.clone())],
                span,
            )],
            |_, ids, builder, inputs, outputs| {
                let x = builder.load(inputs[0], span)?;
                let half = builder.constant(SolveValue::real(arithmetic(), 0.5), span)?;
                let positive = builder.compare(SolveCompareOperator::Greater, x, half, span)?;
                let result = builder.conditional(
                    positive,
                    &[x],
                    vec![real.clone()],
                    span,
                    |region, inputs, outputs| {
                        let x = region.load(inputs[0], span)?;
                        let one = region.constant(SolveValue::real(arithmetic(), 1.0), span)?;
                        let previous =
                            region.binary(SolveBinaryOperator::Subtract, x, one, span)?;
                        let rest = region.call(ids[0], &[previous], span)?;
                        let value = region.binary(SolveBinaryOperator::Add, rest[0], one, span)?;
                        region.store(outputs[0], value, span)
                    },
                    |region, _, outputs| {
                        let zero = region.constant(SolveValue::real(arithmetic(), 0.0), span)?;
                        region.store(outputs[0], zero, span)
                    },
                )?;
                builder.store(outputs[0], result[0], span)
            },
        )?;
        table.add_owner(
            identity(2),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(real.clone())],
            span,
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span)?;
                let result = builder.call(ids[0], &[x], span)?;
                builder.store(outputs[0], result[0], span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn call(
    compiled: &CompiledPureCallTable,
    table: &SolvePureCallTable,
    owner: usize,
    x: f64,
) -> Result<f64, CompileError> {
    let site = table.owners()[owner].call_site();
    let mut output = [0.0];
    compiled.call_scalar_payload(
        rumoca_eval_solve::PureCallInvocation::Primal(&site),
        &[x],
        &mut output,
        &mut Vec::new(),
        &mut Vec::new(),
    )?;
    Ok(output[0])
}

#[test]
fn compiled_recursive_group_counts_member_invocations_against_the_profile_limit() {
    let table = count_down_table();
    let compiled = compile_pure_call_table(&table).unwrap();
    let limit = f64::from(SolveRecursionProfile::HOSTED.depth_limit());
    for owner in 0..table.owners().len() {
        assert_eq!(call(&compiled, &table, owner, 3.0).unwrap(), 3.0);
        // `limit` member invocations are admitted; one more is refused.
        assert_eq!(
            call(&compiled, &table, owner, limit - 1.0).unwrap(),
            limit - 1.0
        );
        let error = call(&compiled, &table, owner, limit).unwrap_err();
        assert!(error.to_string().contains("depth limit"), "{error}");
        // A refused chain leaves no state behind for the next invocation.
        assert_eq!(call(&compiled, &table, owner, 2.0).unwrap(), 2.0);
    }
}

/// `x := x * 0.5` over `1:1000` while `x > limit`: a compact typed fold that
/// ends at its first false continuation.
fn halving_table() -> SolvePureCallTable {
    let span = fixture_span();
    let real = real_type();
    SolvePureCallTable::construct(arithmetic(), |table| {
        table.add_owner(
            identity(9),
            vec![real.clone(), real.clone()],
            vec![SolvePureCallOutput::result(real.clone())],
            span,
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span)?;
                let limit = builder.load(inputs[1], span)?;
                let domain = rumoca_core::StructuredIndexDomain {
                    binders: vec![rumoca_core::StructuredIndexBinder {
                        provenance: rumoca_core::IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "i".to_string(),
                        lower: 1,
                        upper: 1000,
                        step: 1,
                    }],
                };
                let result = builder.fold_while(
                    domain,
                    &[x],
                    &[limit],
                    span,
                    |predicate, carried, captures, _binders, outputs| {
                        let x = predicate.load(carried[0], span)?;
                        let limit = predicate.load(captures[0], span)?;
                        let above =
                            predicate.compare(SolveCompareOperator::Greater, x, limit, span)?;
                        predicate.store(outputs[0], above, span)
                    },
                    |transition, carried, _, _, outputs| {
                        let x = transition.load(carried[0], span)?;
                        let half =
                            transition.constant(SolveValue::real(arithmetic(), 0.5), span)?;
                        let next =
                            transition.binary(SolveBinaryOperator::Multiply, x, half, span)?;
                        transition.store(outputs[0], next, span)
                    },
                )?;
                builder.store(outputs[0], result[0], span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn compiled_typed_fold_ends_at_its_first_false_continuation() {
    let table = halving_table();
    let compiled = compile_pure_call_table(&table).unwrap();
    let site = table.owners()[0].call_site();
    for (x, limit, expected) in [(1.0, 0.1, 0.0625), (0.05, 0.1, 0.05)] {
        let mut output = [0.0];
        compiled
            .call_scalar_payload(
                rumoca_eval_solve::PureCallInvocation::Primal(&site),
                &[x, limit],
                &mut output,
                &mut Vec::new(),
                &mut Vec::new(),
            )
            .unwrap();
        assert_eq!(output[0], expected);
    }
}

/// The issued reservation is an initial size, not a bound: an owner that calls
/// a leaf from 64 sibling occurrences, each inlined beside the others in one
/// frame, needs more than the reservation (which counts the largest callee
/// once) and links a further chunk. The result is exact through the growth.
#[test]
fn sibling_inline_occurrences_grow_past_the_initial_reservation_and_stay_exact() {
    let span = fixture_span();
    let real = real_type();
    let width = 64;
    let tensor = SolveValueType::tensor(SolveScalarType::real(arithmetic()), vec![width]).unwrap();
    let integer = SolveValueType::scalar(SolveScalarType::integer(arithmetic()));
    let siblings: i64 = 64;
    let table = SolvePureCallTable::construct(arithmetic(), |table| {
        let leaf = table.add_owner(
            identity(1),
            vec![tensor.clone(), tensor.clone(), integer.clone()],
            vec![SolvePureCallOutput::result(real.clone())],
            span,
            |builder, inputs, outputs| {
                let a = builder.load(inputs[0], span)?;
                let b = builder.load(inputs[1], span)?;
                let i = builder.load(inputs[2], span)?;
                let sum = builder.binary(SolveBinaryOperator::Add, a, b, span)?;
                let one = builder.constant(SolveValue::integer(arithmetic(), 1).unwrap(), span)?;
                let first = builder.project_element_dynamic(sum, &[one], span)?;
                let chosen = builder.project_element_dynamic(sum, &[i], span)?;
                let result = builder.binary(SolveBinaryOperator::Add, first, chosen, span)?;
                builder.store(outputs[0], result, span)
            },
        )?;
        table.add_owner(
            identity(2),
            vec![tensor.clone(), tensor.clone(), integer.clone()],
            vec![SolvePureCallOutput::result(real.clone())],
            span,
            |builder, inputs, outputs| {
                let a = builder.load(inputs[0], span)?;
                let b = builder.load(inputs[1], span)?;
                let i = builder.load(inputs[2], span)?;
                let mut sum = builder.constant(SolveValue::real(arithmetic(), 0.0), span)?;
                for offset in 0..siblings {
                    let shift = builder.constant(
                        SolveValue::integer(arithmetic(), offset % 32).unwrap(),
                        span,
                    )?;
                    let index = builder.binary(SolveBinaryOperator::Add, i, shift, span)?;
                    let result = builder.call(leaf, &[a, b, index], span)?;
                    sum = builder.binary(SolveBinaryOperator::Add, sum, result[0], span)?;
                }
                builder.store(outputs[0], sum, span)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let compiled = compile_pure_call_table(&table).unwrap();
    let mut input = vec![1.0; 2 * width as usize];
    input.push(1.0);
    let mut output = [0.0];
    let leaf = table.owners()[0].call_site();
    let leaf = rumoca_eval_solve::PureCallInvocation::Primal(&leaf);
    compiled
        .call_scalar_payload(leaf, &input, &mut output, &mut Vec::new(), &mut Vec::new())
        .unwrap();
    assert_eq!(output, [4.0]);
    let outer = table.owners()[1].call_site();
    let outer = rumoca_eval_solve::PureCallInvocation::Primal(&outer);
    assert!(compiled.executes(outer));
    let before = crate::emit::grown_chunks_on_this_thread();
    compiled
        .call_scalar_payload(outer, &input, &mut output, &mut Vec::new(), &mut Vec::new())
        .unwrap();
    assert_eq!(
        output,
        [256.0],
        "64 siblings of 4.0 each, exact through the growth"
    );
    assert!(
        crate::emit::grown_chunks_on_this_thread() > before,
        "the 64 side-by-side occurrences exceed the initial reservation {}",
        table.largest_frame_reservation()
    );
}
