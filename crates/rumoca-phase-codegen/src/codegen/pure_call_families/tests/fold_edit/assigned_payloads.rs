use super::*;

fn owner(table: &mut Builder) -> Owner {
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    table.add_owner(
        identity(1660),
        vec![vector(), boolean],
        vec![
            solve::SolvePureCallOutput::result(vector()),
            solve::SolvePureCallOutput::assertion_predicate(),
            solve::SolvePureCallOutput::assertion_predicate(),
        ],
        span(1),
        |b, inputs, outputs| {
            let input = b.load(inputs[0], span(2))?;
            let enabled = b.load(inputs[1], span(3))?;
            let source = b.unary(solve::SolveUnaryOperator::Negate, input, span(4))?;
            let state = b.present_assigned_state(source, span(5))?;
            let one = b.constant(solve::SolveValue::integer(profile(), 1).unwrap(), span(6))?;
            let replacement = b.constant(solve::SolveValue::real(profile(), 77.0), span(7))?;
            // The source can be reused by this update, so the state needs
            // its original snapshot. A projected copy has the same issue.
            let mutated = b.update_element(source, replacement, &[one], span(8))?;
            let observed = b.project_element(mutated, vec![0], span(9))?;
            let (_, forwarded) = b.conditional_assigned(
                enabled,
                (&[], &[state]),
                (vec![], vec![vector()]),
                span(10),
                |r, _, states, _| r.store_assigned_state(0, states[0], span(11)),
                |r, _, _, _| {
                    let absent = r.absent_assigned_state(vector(), span(12))?;
                    r.store_assigned_state(0, absent, span(13))
                },
            )?;
            let result = b.fold_with_assigned(
                direct::domain(1, 1),
                &[input],
                &[observed],
                &forwarded,
                span(14),
                |r, states, _, captures, binders, out| {
                    let current = r.load(captures[0], span(15))?;
                    let index = r.load(binders[0], span(16))?;
                    let assertion = r.assertion_output(1, span(17))?;
                    let projected = r.require_assigned_state(assertion, states[0], span(18))?;
                    let changed = r.update_element(projected, current, &[index], span(19))?;
                    let after = r.project_element(changed, vec![0], span(20))?;
                    let assertion = r.assertion_output(2, span(21))?;
                    let original = r.require_assigned_state(assertion, states[0], span(22))?;
                    let before = r.project_element(original, vec![0], span(23))?;
                    let values =
                        r.construct_aggregate(&[before, after, current], vec![3], span(24))?;
                    r.store(out[0], values, span(25))
                },
            )?;
            let yes = b.constant(solve::SolveValue::boolean(true), span(26))?;
            b.store(outputs[0], result[0], span(27))?;
            b.store(outputs[1], yes, span(28))?;
            b.store(outputs[2], yes, span(29))
        },
    )
}

#[test]
fn borrowed_assigned_payloads_preserve_snapshots_and_the_first_failed_read() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        owner(table)?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("assigned_payloads_are_read_only", EMIT)
        .unwrap();
    let mut source = env
        .get_template("assigned_payloads_are_read_only")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert!(source.contains("v0=(const double*)in["));
    assert!(source.contains("memcpy(v0, r"));
    assert!(source.contains("_true(call_in,call_out,observer RMC_TYPED_CHILD)"));
    assert!(source.contains("_false(call_in,call_out,observer RMC_TYPED_CHILD)"));
    assert!(
        source
            .lines()
            .any(|line| line.starts_with("const double* r") && line.contains("=v0;"))
    );
    source.push_str(
        r#"
static int observe(void* context, size_t predicate, const void* const captures[], size_t count) {
    (void)predicate; (void)captures;
    assert(count==0);
    ++*(int*)context;
    return 0;
}
int main(void) {
    double input[]={2,3,5}, enabled=1, out[]={11,13,17,19,23};
    const double* args[]={input,&enabled};
    int errors=0;
    RmcAssertionObserver observer={&errors,observe};
    assert(rumoca_scalar_pure_0(args,out,&observer)==0);
    assert(errors==0);
    assert(memcmp(out,(double[]){-2,77,77,1,1},sizeof(out))==0);
    enabled=0;
    assert(rumoca_scalar_pure_0(args,out,&observer)==2);
    assert(errors==1);
    assert(memcmp(out,(double[]){-2,77,77,1,1},sizeof(out))==0);
    assert(memcmp(input,(double[]){2,3,5},sizeof(input))==0);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

fn publication_owner(table: &mut Builder, negate: solve::SolvePureCallOwnerId) -> Owner {
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    table.add_owner(
        identity(1663),
        vec![vector(), boolean.clone(), boolean],
        vec![
            solve::SolvePureCallOutput::result(vector()),
            solve::SolvePureCallOutput::assertion_predicate(),
            solve::SolvePureCallOutput::assertion_predicate(),
        ],
        span(30),
        |b, inputs, outputs| {
            let input = b.load(inputs[0], span(31))?;
            let enabled = b.load(inputs[1], span(32))?;
            let permit = b.load(inputs[2], span(33))?;
            let (_, states) = b.conditional_assigned(
                enabled,
                (&[input, permit], &[]),
                (vec![], vec![vector()]),
                span(34),
                |r, inputs, _, _| {
                    let input = r.load(inputs[0], span(35))?;
                    let permit = r.load(inputs[1], span(36))?;
                    let result = r.emit_call(negate, &[input], span(37))?;
                    let state = r.present_assigned_state(result.registers()[0], span(38))?;
                    r.store_assigned_state(0, state, span(39))?;
                    let assertion = r.assertion_output(1, span(40))?;
                    r.check_assertion(assertion, permit, &[], span(41), |_, _, _| Ok(()))?;
                    Ok(())
                },
                |r, inputs, _, _| {
                    let input = r.load(inputs[0], span(42))?;
                    let state = r.present_assigned_state(input, span(43))?;
                    r.store_assigned_state(0, state, span(44))
                },
            )?;
            let assertion = b.assertion_output(2, span(45))?;
            let result = b.require_assigned_state(assertion, states[0], span(46))?;
            b.store(outputs[0], result, span(47))?;
            let yes = b.constant(solve::SolveValue::boolean(true), span(48))?;
            b.store(outputs[1], yes, span(49))?;
            b.store(outputs[2], yes, span(50))
        },
    )
}

#[test]
fn assigned_payload_uses_private_result_storage_and_preserves_late_fault() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let negate = negation(table, 1659, 1)?;
        publication_owner(table, negate)?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("private_assigned_payload", EMIT).unwrap();
    let mut source = env
        .get_template("private_assigned_payload")
        .unwrap()
        .render(minijinja::context! {table => families.owners_value()})
        .unwrap();
    let direct_output = "=(double*)RMC_TYPED_OUTPUT(out[0+2*0+1], double)";
    let copied_output = "memcpy(RMC_TYPED_OUTPUT(out[0+2*0+1], double)";
    assert_eq!(source.matches(direct_output).count(), 1);
    assert_eq!(source.matches(copied_output).count(), 1);
    source.push_str(
        r#"
static int observe(void* context, size_t predicate, const void* const captures[], size_t count) {
    (void)captures;
    assert(predicate==1 && count==0);
    ++*(int*)context;
    return 0;
}
int main(void) {
    double enabled=1, permit=1, storage[]={2,3,5,17,19};
    const double* args[]={storage,&enabled,&permit};
    int errors=0;
    RmcAssertionObserver observer={&errors,observe};
    assert(rumoca_scalar_pure_1(args,storage,&observer)==0);
    assert(memcmp(storage,(double[]){-2,-3,-5,1,1},sizeof(storage))==0);
    permit=0;
    assert(rumoca_scalar_pure_1(args,storage,&observer)==2);
    assert(errors==1);
    assert(memcmp(storage,(double[]){-2,-3,-5,1,1},sizeof(storage))==0);
    enabled=0;
    assert(rumoca_scalar_pure_1(args,storage,&observer)==0);
    assert(errors==1);
    assert(memcmp(storage,(double[]){-2,-3,-5,1,1},sizeof(storage))==0);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

fn guard_only_capture(table: &mut Builder) -> Owner {
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()));
    let at = span(1670);
    table.add_owner(
        identity(1670),
        vec![real.clone()],
        vec![solve::SolvePureCallOutput::result(real.clone())],
        at,
        |b, inputs, outputs| {
            let seed = b.load(inputs[0], at)?;
            let used = b.present_assigned_state(seed, at)?;
            let unused = b.absent_assigned_state(real.clone(), at)?;
            let enabled = b.constant(solve::SolveValue::boolean(true), at)?;
            let (result, _) = b.conditional_assigned(
                enabled,
                (&[seed], &[unused, used]),
                (vec![real], vec![]),
                at,
                |r, args, states, out| {
                    let start = r.load(args[0], at)?;
                    let values = r.fold_while_assigned(
                        direct::domain(1, 1),
                        &[start],
                        (&[], &[states[1], states[0]]),
                        at,
                        |g, tags, _, _, _, output| {
                            let present = g.assigned_state_is_present(tags[0], at)?;
                            g.store(output[0], present, at)
                        },
                        |t, _, carried, _, _, output| {
                            let old = t.load(carried[0], at)?;
                            let next = t.unary(solve::SolveUnaryOperator::Negate, old, at)?;
                            t.store(output[0], next, at)
                        },
                    )?;
                    r.store(out[0], values[0], at)
                },
                |r, args, _, out| {
                    let start = r.load(args[0], at)?;
                    r.store(out[0], start, at)
                },
            )?;
            b.store(outputs[0], result[0], at)
        },
    )
}

#[test]
fn only_a_nested_guard_reads_the_transposed_capture() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        guard_only_capture(table)?;
        Ok(())
    })
    .unwrap();
    let wire = serde_json::to_vec(&table).unwrap();
    let replayed = serde_json::from_slice(&wire).unwrap();
    let families = PureCallFamilies::new(&replayed).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("nested_state", EMIT).unwrap();
    let mut source = env
        .get_template("nested_state")
        .unwrap()
        .render(minijinja::context! {table => families.owners_value()})
        .unwrap();
    assert_eq!(source.matches("=*(const bool*)in[").count(), 2, "{source}");
    assert!(source.contains("present1=*(const bool*)in[1+2*1]"));
    assert!(source.contains("present0=*(const bool*)in[2+2*0]"));
    source.push_str(
        r#"
int main(void) {
    double x=3, result=0;
    const double* args[]={&x};
    assert(rumoca_scalar_pure_0(args,&result,NULL)==0);
    assert(result==-3 && x==3);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
