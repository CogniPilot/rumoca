use super::*;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Case {
    Normal,
    ReadOldAfterBranch,
    SwapOnFalse,
    ReadDuplicateAfterWrite,
    ForwardUnusedDuplicate,
    ReadForwardedDuplicateAfterWrite,
}

fn integer<'p>(
    b: &mut solve::TypedProgramBuilder<'p>,
    value: i64,
) -> Result<solve::ProgramRegister<'p>, solve::SolveProgramConstructionError> {
    b.constant(
        solve::SolveValue::integer(profile(), value).unwrap(),
        span(1),
    )
}

fn edit_both<'p>(
    b: &mut solve::TypedProgramBuilder<'p>,
    inputs: &[solve::ProgramSlot<'p>],
    outputs: &[solve::ProgramSlot<'p>],
    case: Case,
) -> Result<(), solve::SolveProgramConstructionError> {
    let a = b.load(inputs[0], span(2))?;
    let other = b.load(inputs[1], span(3))?;
    let index = b.load(inputs[2], span(4))?;
    let fault = b.load(inputs[3], span(5))?;
    let zero = integer(b, 0)?;
    let three = integer(b, 3)?;
    let offset = b.select(fault, three, zero, span(6))?;
    let coordinate = b.binary(solve::SolveBinaryOperator::Add, index, offset, span(7))?;
    let a0 = b.project_element(a, vec![0], span(8))?;
    let b0 = b.project_element(other, vec![0], span(9))?;
    let new_a = b.update_element(a, b0, &[coordinate], span(10))?;
    // Always use the valid index on the second carry. On step three a
    // failing first update happens after an earlier iteration wrote both.
    let new_b = b.update_element(other, a0, &[index], span(11))?;
    let duplicate = b.load(inputs[4], span(39))?;
    let observed = match case {
        Case::ReadDuplicateAfterWrite => {
            b.project_element_dynamic(duplicate, &[index], span(40))?
        }
        Case::ForwardUnusedDuplicate | Case::ReadForwardedDuplicateAfterWrite => b.conditional(
            fault,
            &[duplicate, index, a0],
            vec![solve::SolveValueType::scalar(solve::SolveScalarType::real(
                profile(),
            ))],
            span(43),
            |b, captures, out| {
                let value = b.load(captures[2], span(44))?;
                b.store(out[0], value, span(45))
            },
            |b, captures, out| {
                let old = b.load(captures[0], span(46))?;
                let index = b.load(captures[1], span(47))?;
                let observed = if case == Case::ReadForwardedDuplicateAfterWrite {
                    b.project_element_dynamic(old, &[index], span(48))?
                } else {
                    b.load(captures[2], span(49))?
                };
                b.store(out[0], observed, span(50))
            },
        )?[0],
        _ => a0,
    };
    b.store(outputs[0], new_a, span(12))?;
    b.store(outputs[1], new_b, span(13))?;
    b.store(outputs[2], observed, span(14))
}

fn forward_both<'p>(
    b: &mut solve::TypedProgramBuilder<'p>,
    inputs: &[solve::ProgramSlot<'p>],
    outputs: &[solve::ProgramSlot<'p>],
    swap: bool,
) -> Result<(), solve::SolveProgramConstructionError> {
    let a = b.load(inputs[0], span(27))?;
    let other = b.load(inputs[1], span(28))?;
    let (left, right) = if swap {
        (other, a)
    } else {
        (b.load(inputs[4], span(41))?, b.load(inputs[5], span(42))?)
    };
    b.store(outputs[0], left, span(29))?;
    b.store(outputs[1], right, span(30))?;
    let a0 = b.project_element(a, vec![0], span(31))?;
    b.store(outputs[2], a0, span(32))
}

fn branch<'p>(
    b: &mut solve::TypedProgramBuilder<'p>,
    active: solve::ProgramRegister<'p>,
    args: &[solve::ProgramRegister<'p>],
    types: Vec<solve::SolveValueType>,
    case: Case,
    assigned: bool,
) -> Result<Vec<solve::ProgramRegister<'p>>, solve::SolveProgramConstructionError> {
    let swap = case == Case::SwapOnFalse;
    if !assigned {
        return b.conditional(
            active,
            args,
            types,
            span(26),
            |b, inputs, outputs| edit_both(b, inputs, outputs, case),
            |b, inputs, outputs| forward_both(b, inputs, outputs, swap),
        );
    }
    let tag = b.present_assigned_state(active, span(26))?;
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let (mut next, tags) = b.conditional_assigned(
        active,
        (args, &[tag]),
        (types, vec![boolean]),
        span(26),
        |b, inputs, tags, outputs| {
            edit_both(b, inputs, outputs, case)?;
            b.store_assigned_state(0, tags[0], span(26))
        },
        |b, inputs, tags, outputs| {
            forward_both(b, inputs, outputs, swap)?;
            b.store_assigned_state(0, tags[0], span(26))
        },
    )?;
    let present = b.assigned_state_is_present(tags[0], span(26))?;
    let absent = b.constant(solve::SolveValue::real(profile(), -1.0), span(26))?;
    next[2] = b.select(present, next[2], absent, span(26))?;
    Ok(next)
}

fn owner_for_case(table: &mut Builder, case: Case, assigned: bool) -> Owner {
    let real = solve::SolveScalarType::real(profile());
    let vector = solve::SolveValueType::tensor(real, vec![4]).unwrap();
    let scalar = solve::SolveValueType::scalar(real);
    let types = vec![vector.clone(), vector.clone(), scalar];
    table.add_owner(
        identity(1650 + case as u64),
        vec![
            vector.clone(),
            vector,
            solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
        ],
        types
            .iter()
            .cloned()
            .map(solve::SolvePureCallOutput::result)
            .collect(),
        span(15),
        |b, inputs, outputs| {
            let a = b.load(inputs[0], span(16))?;
            let other = b.load(inputs[1], span(17))?;
            let fault = b.load(inputs[2], span(18))?;
            let zero = b.constant(solve::SolveValue::real(profile(), 0.0), span(19))?;
            let result = b.fold(
                domain(1, 3),
                &[a, other, zero],
                &[fault],
                span(20),
                |b, carries, captures, binders, out| {
                    let a = b.load(carries[0], span(21))?;
                    let other = b.load(carries[1], span(22))?;
                    let index = b.load(binders[0], span(23))?;
                    let fault = b.load(captures[0], span(24))?;
                    let two = integer(b, 2)?;
                    let active =
                        b.compare(solve::SolveCompareOperator::NotEqual, index, two, span(25))?;
                    let args = &[a, other, index, fault, a, other];
                    let next = branch(b, active, args, types, case, assigned)?;
                    let mut observation = next[2];
                    if case == Case::ReadOldAfterBranch {
                        let old_a = b.project_element(a, vec![0], span(33))?;
                        observation = b.binary(
                            solve::SolveBinaryOperator::Add,
                            observation,
                            old_a,
                            span(34),
                        )?;
                    }
                    b.store(out[0], next[0], span(35))?;
                    b.store(out[1], next[1], span(36))?;
                    b.store(out[2], observation, span(37))
                },
            )?;
            for (slot, register) in outputs.iter().zip(result) {
                b.store(*slot, register, span(38))?;
            }
            Ok(())
        },
    )
}

#[test]
fn conditional_fold_carries_reuse_only_matching_consumed_captures() {
    for assigned in [false, true] {
        check_conditional_fold(assigned);
    }
}

fn check_conditional_fold(assigned: bool) {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        for case in [
            Case::Normal,
            Case::ReadOldAfterBranch,
            Case::SwapOnFalse,
            Case::ReadDuplicateAfterWrite,
            Case::ForwardUnusedDuplicate,
            Case::ReadForwardedDuplicateAfterWrite,
        ] {
            owner_for_case(table, case, assigned)?;
        }
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("conditional_fold_storage", EMIT).unwrap();
    let mut source = env
        .get_template("conditional_fold_storage")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert_eq!(source.matches("=(double*)out[0]; (void)r").count(), 4);
    assert_eq!(source.matches("=(double*)out[1]; (void)r").count(), 10);
    source.push_str(
        r#"
int main(void) {
    double left[]={2,3,5,7}, right[]={11,13,17,19}, fault=0, out[9];
    const double* args[]={left,right,&fault};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(memcmp(out,(double[]){11,3,2,7,2,13,11,19,11},sizeof(out))==0);
    assert(rumoca_scalar_pure_1(args,out,NULL)==0);
    assert(memcmp(out,(double[]){11,3,2,7,2,13,11,19,22},sizeof(out))==0);
    assert(rumoca_scalar_pure_2(args,out,NULL)==0);
    assert(memcmp(out,(double[]){2,13,11,19,11,3,2,7,2},sizeof(out))==0);
    assert(rumoca_scalar_pure_3(args,out,NULL)==0);
    assert(memcmp(out,(double[]){11,3,2,7,2,13,11,19,5},sizeof(out))==0);
    assert(rumoca_scalar_pure_4(args,out,NULL)==0);
    assert(memcmp(out,(double[]){11,3,2,7,2,13,11,19,11},sizeof(out))==0);
    assert(rumoca_scalar_pure_5(args,out,NULL)==0);
    assert(memcmp(out,(double[]){11,3,2,7,2,13,11,19,5},sizeof(out))==0);
    fault=1;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    assert(memcmp(out,(double[]){11,3,2,7,2,13,11,19,5},sizeof(out))==0);
    assert(memcmp(left,(double[]){2,3,5,7},sizeof(left))==0);
    assert(memcmp(right,(double[]){11,13,17,19},sizeof(right))==0);
    return 0;
}

"#,
    );
    super::super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

fn sparse_branch_owner(table: &mut Builder, last: i64, late_read: bool) -> Owner {
    let real = solve::SolveScalarType::real(profile());
    let array = solve::SolveValueType::tensor(real, vec![4]).unwrap();
    let scalar = solve::SolveValueType::scalar(real);
    table.add_owner(
        identity(1700 + 2 * last as u64 + u64::from(late_read)),
        vec![array.clone()],
        vec![
            solve::SolvePureCallOutput::result(array.clone()),
            solve::SolvePureCallOutput::result(scalar),
        ],
        span(51),
        |b, inputs, outputs| {
            let initial = b.load(inputs[0], span(52))?;
            let zero = b.constant(solve::SolveValue::real(profile(), 0.0), span(53))?;
            let result = b.fold(
                domain(1, last),
                &[initial, zero],
                &[],
                span(54),
                |b, carries, _, binders, out| {
                    let old = b.load(carries[0], span(55))?;
                    let index = b.load(binders[0], span(56))?;
                    let two = integer(b, 2)?;
                    let active =
                        b.compare(solve::SolveCompareOperator::NotEqual, index, two, span(57))?;
                    let next = b.conditional(
                        active,
                        &[old, index],
                        vec![array],
                        span(58),
                        |b, captures, out| {
                            let old = b.load(captures[0], span(59))?;
                            let index = b.load(captures[1], span(60))?;
                            let next = update(b, old, index, 9.0)?;
                            b.store(out[0], next, span(61))
                        },
                        |b, captures, out| {
                            let old = b.load(captures[0], span(62))?;
                            b.store(out[0], old, span(63))
                        },
                    )?;
                    let observed = if late_read {
                        b.project_element_dynamic(old, &[index], span(64))?
                    } else {
                        b.load(carries[1], span(65))?
                    };
                    b.store(out[0], next[0], span(66))?;
                    b.store(out[1], observed, span(67))
                },
            )?;
            b.store(outputs[0], result[0], span(68))?;
            b.store(outputs[1], result[1], span(69))
        },
    )
}

#[test]
fn sparse_branch_writes_private_carry_when_no_old_read_survives() {
    let table = solve::SolvePureCallTable::construct(profile(), |b| {
        sparse_branch_owner(b, 4, false)?;
        sparse_branch_owner(b, 5, false)?;
        sparse_branch_owner(b, 4, true)?;
        Ok(())
    })
    .unwrap();
    let plans = rumoca_phase_solve::staged_outputs::PrivateStagedOutputs::for_table(&table);
    for (owner, direct) in table.owners().iter().zip([true, true, false]) {
        assert_eq!(plans.direct_fold_edits(owner.body()).is_some(), direct);
    }
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("sparse_branch_storage", EMIT).unwrap();
    let mut source = env
        .get_template("sparse_branch_storage")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert_eq!(source.matches("delta->index=index").count(), 1);
    source.push_str(
        r#"
int main(void) {
    double original[]={2,3,5,7}, out[5];
    const double* args[]={original};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(memcmp(out,(double[]){9,3,9,9,0},sizeof(out))==0);
    for (size_t i=0; i<5; ++i) out[i]=(double)(31+i);
    assert(rumoca_scalar_pure_1(args,out,NULL)==1);
    assert(memcmp(out,(double[]){31,32,33,34,35},sizeof(out))==0);
    assert(rumoca_scalar_pure_2(args,out,NULL)==0);
    assert(memcmp(out,(double[]){9,3,9,9,7},sizeof(out))==0);
    assert(memcmp(original,(double[]){2,3,5,7},sizeof(original))==0);
    return 0;
}
"#,
    );
    super::super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
