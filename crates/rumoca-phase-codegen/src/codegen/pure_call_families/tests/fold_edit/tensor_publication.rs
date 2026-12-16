use super::*;

fn publication_table() -> solve::SolvePureCallTable {
    solve::SolvePureCallTable::construct(profile(), |table| {
        let negate = negation(table, 1659, 1)?;
        let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
        table.add_owner(
            identity(1661),
            vec![vector(), boolean.clone(), boolean],
            vec![
                solve::SolvePureCallOutput::result(vector()),
                solve::SolvePureCallOutput::assertion_predicate(),
            ],
            span(20),
            |b, inputs, outputs| {
                let input = b.load(inputs[0], span(21))?;
                let keep = b.load(inputs[1], span(22))?;
                let valid = b.load(inputs[2], span(23))?;
                let (result, _) = b.conditional_assigned(
                    keep,
                    (&[input], &[]),
                    (vec![vector()], vec![]),
                    span(24),
                    |r, inputs, _, out| {
                        let input = r.load(inputs[0], span(25))?;
                        r.store(out[0], input, span(26))
                    },
                    |r, inputs, _, out| {
                        let input = r.load(inputs[0], span(27))?;
                        let result = r.emit_call(negate, &[input], span(28))?;
                        r.store(out[0], result.registers()[0], span(29))
                    },
                )?;
                b.store(outputs[0], result[0], span(30))?;
                let assertion = b.assertion_output(1, span(31))?;
                b.check_assertion(assertion, valid, &[], span(32), |_, _, _| Ok(()))?;
                b.store(outputs[1], valid, span(33))
            },
        )?;
        table.add_owner(
            identity(1662),
            vec![vector(), vector()],
            vec![
                solve::SolvePureCallOutput::result(vector()),
                solve::SolvePureCallOutput::result(vector()),
            ],
            span(34),
            |b, inputs, outputs| {
                let left = b.load(inputs[0], span(35))?;
                let right = b.load(inputs[1], span(36))?;
                b.store(outputs[0], right, span(37))?;
                b.store(outputs[1], left, span(38))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn publication_source(table: &solve::SolvePureCallTable) -> String {
    let families = PureCallFamilies::new(table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("tensor_publication", EMIT).unwrap();
    env.get_template("tensor_publication")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap()
}

#[test]
fn tensor_publication_stays_after_the_last_assertion_and_respects_caller_aliases() {
    let mut source = publication_source(&publication_table());
    let direct_publications = source
        .lines()
        .filter(|line| line.contains("memcpy(RMC_TYPED_OUTPUT(out[0], double), r"))
        .count();
    // The true arm forwards a borrowed input. The false arm builds
    // directly into the private destination. The outer result remains
    // staged until the assertion succeeds.
    assert_eq!(direct_publications, 2, "{source}");
    assert!(
        source.contains("(*)[3])RMC_TYPED_OUTPUT(out[0], double)"),
        "{source}"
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
    double keep=1, valid=1, storage[]={2,3,5,7};
    const double* args[]={storage,&keep,&valid};
    int errors=0;
    RmcAssertionObserver observer={&errors,observe};
    assert(rumoca_scalar_pure_1(args,storage,&observer)==0);
    assert(memcmp(storage,(double[]){2,3,5,1},sizeof(storage))==0);
    keep=0;
    valid=0;
    assert(rumoca_scalar_pure_1(args,storage,&observer)==2);
    assert(errors==1);
    assert(memcmp(storage,(double[]){2,3,5,1},sizeof(storage))==0);
    valid=1;
    assert(rumoca_scalar_pure_1(args,storage,&observer)==0);
    assert(memcmp(storage,(double[]){-2,-3,-5,1},sizeof(storage))==0);
    double pair[]={2,3,5,7,11,13};
    const double* swap_args[]={pair,pair+3};
    assert(rumoca_scalar_pure_2(swap_args,pair,NULL)==0);
    assert(memcmp(pair,(double[]){7,11,13,2,3,5},sizeof(pair))==0);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

#[test]
fn a_conditional_update_builds_into_private_result_storage() {
    let at = span(1);
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1663),
            vec![vector(), integer, boolean],
            vec![solve::SolvePureCallOutput::result(vector())],
            at,
            |b, inputs, outputs| {
                let original = b.load(inputs[0], at)?;
                let index = b.load(inputs[1], at)?;
                let patch = b.load(inputs[2], at)?;
                let result = b.conditional(
                    patch,
                    &[original, index],
                    vec![vector()],
                    at,
                    |r, inputs, outputs| {
                        let original = r.load(inputs[0], at)?;
                        let index = r.load(inputs[1], at)?;
                        let first = r.project_element(original, vec![0], at)?;
                        let updated = r.update_element(original, first, &[index], at)?;
                        r.store(outputs[0], updated, at)
                    },
                    |r, inputs, outputs| {
                        let original = r.load(inputs[0], at)?;
                        r.store(outputs[0], original, at)
                    },
                )?;
                b.store(outputs[0], result[0], at)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut source = publication_source(&table);
    assert_eq!(
        source
            .matches("(*)[3])RMC_TYPED_OUTPUT(out[0], double)")
            .count(),
        1,
        "{source}"
    );
    source.push_str(
        r#"
int main(void) {
    double index=2, patch=1, storage[]={2,3,5};
    const double* args[]={storage,&index,&patch};
    assert(rumoca_scalar_pure_0(args,storage,NULL)==0);
    assert(memcmp(storage,(double[]){2,2,5},sizeof(storage))==0);
    index=4;
    assert(rumoca_scalar_pure_0(args,storage,NULL)!=0);
    assert(memcmp(storage,(double[]){2,2,5},sizeof(storage))==0);
    patch=0;
    assert(rumoca_scalar_pure_0(args,storage,NULL)==0);
    assert(memcmp(storage,(double[]){2,2,5},sizeof(storage))==0);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(&source, &["-Wrestrict"]);
}
