use super::*;

pub(super) fn passes(upper: i64) -> rumoca_core::StructuredIndexDomain {
    rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

pub(super) fn guarded_fold<'a>(
    b: &mut solve::TypedProgramBuilder<'a>,
    seed: solve::ProgramRegister<'a>,
    bound: solve::ProgramRegister<'a>,
    shift: solve::ProgramRegister<'a>,
) -> Result<solve::ProgramRegister<'a>, solve::SolveProgramConstructionError> {
    let at = span(1800);
    Ok(b.fold_while(
        passes(5),
        &[seed],
        &[bound, shift],
        at,
        |r, _, captures, binders, out| {
            let index = r.load(binders[0], at)?;
            let bound = r.load(captures[0], at)?;
            let more = r.compare(solve::SolveCompareOperator::Less, index, bound, at)?;
            r.store(out[0], more, at)
        },
        |r, carry, captures, binders, out| {
            let array = r.load(carry[0], at)?;
            let index = r.load(binders[0], at)?;
            let shift = r.load(captures[1], at)?;
            let index = r.binary(solve::SolveBinaryOperator::Add, index, shift, at)?;
            let value = r.constant(solve::SolveValue::real(profile(), -1.0), at)?;
            let next = r.update_element(array, value, &[index], at)?;
            r.store(out[0], next, at)
        },
    )?[0])
}

pub(super) fn choose<'a>(
    b: &mut solve::TypedProgramBuilder<'a>,
    test: solve::ProgramRegister<'a>,
    yes: solve::ProgramRegister<'a>,
    no: solve::ProgramRegister<'a>,
) -> Result<solve::ProgramRegister<'a>, solve::SolveProgramConstructionError> {
    let at = span(1800);
    Ok(b.conditional(
        test,
        &[yes, no],
        vec![vector()],
        at,
        |r, inputs, out| {
            let array = r.load(inputs[0], at)?;
            r.store(out[0], array, at)
        },
        |r, inputs, out| {
            let array = r.load(inputs[1], at)?;
            r.store(out[0], array, at)
        },
    )?[0])
}

fn guarded_update(table: &mut Builder) -> Owner {
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let at = span(1800);
    table.add_owner(
        identity(1800),
        vec![vector(), integer.clone(), boolean, integer],
        vec![solve::SolvePureCallOutput::result(vector())],
        at,
        |b, inputs, outputs| {
            let original = b.load(inputs[0], at)?;
            let bound = b.load(inputs[1], at)?;
            let choose_new = b.load(inputs[2], at)?;
            let shift = b.load(inputs[3], at)?;
            let folded = guarded_fold(b, original, bound, shift)?;
            let selected = choose(b, choose_new, folded, original)?;
            b.store(outputs[0], selected, at)
        },
    )
}

fn writes_before_reader(table: &mut Builder) -> Owner {
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let at = span(1801);
    table.add_owner(
        identity(1801),
        vec![vector(), vector(), integer.clone(), boolean, integer],
        vec![solve::SolvePureCallOutput::result(vector()); 2],
        at,
        |b, inputs, outputs| {
            let first = b.load(inputs[0], at)?;
            let second = b.load(inputs[1], at)?;
            let bound = b.load(inputs[2], at)?;
            let guard = b.load(inputs[3], at)?;
            let shift = b.load(inputs[4], at)?;
            let result = b.fold(
                passes(1),
                &[first, second],
                &[bound, guard, shift],
                at,
                |r, carries, captures, _, out| {
                    let incoming = r.load(carries[0], at)?;
                    let replacement = r.load(carries[1], at)?;
                    let limit = r.load(captures[0], at)?;
                    let test = r.load(captures[1], at)?;
                    let shift = r.load(captures[2], at)?;
                    let snapshot = guarded_fold(r, incoming, limit, shift)?;
                    r.store(out[0], replacement, at)?;
                    let chosen = choose(r, test, snapshot, replacement)?;
                    r.store(out[1], chosen, at)
                },
            )?;
            b.store(outputs[0], result[0], at)?;
            b.store(outputs[1], result[1], at)
        },
    )
}

fn bound_caller(table: &mut Builder, callee: solve::SolvePureCallOwnerId) -> Owner {
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let at = span(1802);
    table.add_owner(
        identity(1802),
        vec![vector(), integer.clone(), integer],
        vec![solve::SolvePureCallOutput::result(vector())],
        at,
        |b, inputs, outputs| {
            let seed = b.load(inputs[0], at)?;
            let bound = b.load(inputs[1], at)?;
            let choose_new = b.constant(solve::SolveValue::boolean(true), at)?;
            let shift = b.load(inputs[2], at)?;
            let result = b.call(callee, &[seed, bound, choose_new, shift], at)?[0];
            b.store(outputs[0], result, at)
        },
    )
}

#[test]
fn deferred_seed_is_refused_across_a_potential_carry_write() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        writes_before_reader(table)?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("aliased_carries", EMIT).unwrap();
    let mut source = env
        .get_template("aliased_carries")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert!(!source.contains("memcpy(carry"), "{source}");
    source.push_str(
        r#"
int main(void) {
    double first[]={2,3,5}, second[]={13,17,19}, out[6];
    double bound=1, select_snapshot=1, shift=0;
    const double* args[]={first,second,&bound,&select_snapshot,&shift};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(!memcmp(out,second,sizeof(second)));
    assert(!memcmp(out+3,first,sizeof(first)));
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
}

#[test]
fn deferred_seed_keeps_the_empty_result_and_materializes_before_edits() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let leaf = guarded_update(table)?;
        bound_caller(table, leaf)?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    let frames = families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let workspace_bytes = table.host_workspace_bytes(&frames).unwrap();
    assert!(workspace_bytes > 0);
    let specialized = families
        .owners()
        .iter()
        .find(|owner| owner["symbol"] == "0_reads_0_b2_1")
        .unwrap();
    assert!(specialized["body"]["fold_carry_abis"]["private_staged_host"]["registers"].is_array());
    check_generated_seed(&families, 0);
    check_generated_seed(&families, workspace_bytes);
}

#[test]
fn deferred_seed_and_early_output_render_modes_are_mutually_exclusive() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        guarded_update(table)?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let body = &families.owners()[0]["body"];
    let (store, output) = body["operations"]
        .as_array()
        .unwrap()
        .iter()
        .enumerate()
        .map(|(index, issued)| (index, &issued["operation"]))
        .find(|(_, op)| op["operation"] == "store")
        .unwrap();
    let carry = serde_json::json!({
        "slot": output["slot"], "store": store, "output": 0,
        "change": { "kind": "direct", "registers": [output["source"]], "conditionals": [] }
    });
    let mut env = crate::codegen::create_environment();
    env.add_template(
        "output_modes",
        r#"{% from "fmi-typed-functions.jinja" import definition %}
{{ definition(body, "test_body", carries=carries, private_outputs=private, bound_outputs=bound) }}"#,
    )
    .unwrap();
    for (carries, private, bound) in [
        (vec![], false, false),
        (vec![carry], false, false),
        (vec![], true, false),
        (vec![], false, true),
    ] {
        let deferred_expected = carries.is_empty() && !private && !bound;
        let source = env
            .get_template("output_modes")
            .unwrap()
            .render(minijinja::context! { body, carries, private, bound })
            .unwrap();
        assert_eq!(
            source.contains("memcpy(carry"),
            deferred_expected,
            "{source}"
        );
    }
}

fn check_generated_seed(families: &PureCallFamilies, workspace_bytes: usize) {
    let mut env = crate::codegen::create_environment();
    let emit = EMIT.replace(
        "{{ functions(table) }}",
        "{{ functions(table, workspace=workspace) }}",
    );
    let emit = if workspace_bytes == 0 {
        emit
    } else {
        format!("#define RMC_TYPED_WORKSPACE_OFFSET 0\n{emit}")
    };
    env.add_template("deferred_seed", &emit).unwrap();
    let mut source = env
        .get_template("deferred_seed")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(),
            workspace => workspace_bytes > 0,
            fmi => serde_json::json!({ "local_tensor_bytes": 0 }),
        })
        .unwrap();
    assert!(source.contains("memcpy(carry"), "{source}");
    if workspace_bytes > 0 {
        assert!(source.contains("#define carry") && source.contains("#undef carry"));
        source.push_str(&format!(
            "\n_Alignas(64) static unsigned char workspace[{workspace_bytes}];\n\
             #define evaluate(args, out) rumoca_scalar_pure_0(args,out,NULL,workspace)\n"
        ));
    } else {
        source.push_str("\n#define evaluate(args, out) rumoca_scalar_pure_0(args,out,NULL)\n");
    }
    source.push_str(
        r#"
int main(void) {
    double original[]={2,3,5}, saved[]={2,3,5}, out[3];
    double bound=1, choose_new=1, shift=0;
    const double *args[]={original,&bound,&choose_new,&shift};
    assert(evaluate(args,out)==0);
    assert(memcmp(out,saved,sizeof(out))==0);
    bound=3;
    assert(evaluate(args,out)==0);
    assert(out[0]==-1 && out[1]==-1 && out[2]==5);
    choose_new=0;
    assert(evaluate(args,out)==0);
    assert(memcmp(out,saved,sizeof(out))==0);
    choose_new=1;
    shift=3;
    assert(evaluate(args,out)==1);
    assert(memcmp(out,saved,sizeof(out))==0);
    shift=0;
    bound=5;
    assert(evaluate(args,out)==1);
    assert(memcmp(out,saved,sizeof(out))==0);
    assert(memcmp(original,saved,sizeof(original))==0);
    bound=2;
    assert(evaluate(args,out)==0);
    assert(out[0]==-1 && out[1]==3 && out[2]==5);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
