use super::*;
use solve::{SolveBinaryOperator as Binary, SolveCompareOperator as Compare};

fn invariant_guarded_fold(table: &mut Builder) -> Owner {
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: 4,
            step: 1,
        }],
    };
    let at = span(1679);
    table.add_owner(
        identity(1679),
        vec![boolean],
        vec![solve::SolvePureCallOutput::result(integer)],
        at,
        |b, inputs, outputs| {
            let enabled = b.load(inputs[0], at)?;
            let seed = b.constant(solve::SolveValue::integer(profile(), 0).unwrap(), at)?;
            let values = b.fold_while(
                domain,
                &[seed],
                &[enabled],
                at,
                |r, _, captures, _, out| {
                    let enabled = r.load(captures[0], at)?;
                    r.store(out[0], enabled, at)
                },
                |r, carried, _, binders, out| {
                    let total = r.load(carried[0], at)?;
                    let pass = r.load(binders[0], at)?;
                    let next = r.binary(Binary::Add, total, pass, at)?;
                    r.store(out[0], next, at)
                },
            )?;
            b.store(outputs[0], values[0], at)
        },
    )
}

#[test]
fn an_invariant_fmi_fold_guard_runs_before_the_counted_loop() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        invariant_guarded_fold(table)?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("invariant_guard", EMIT).unwrap();
    let mut source = env
        .get_template("invariant_guard")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert!(source.contains("if (fold_continue[0]) {\nfor"), "{source}");
    assert!(!source.contains("fold_done"), "{source}");
    source.push_str(
        r#"
int main(void) {
    bool enabled=false;
    int64_t result=-1;
    const void* args[]={&enabled};
    void* out[]={&result};
    assert(rumoca_pure_0(args,out,NULL)==0 && result==0);
    enabled=true;
    assert(rumoca_pure_0(args,out,NULL)==0 && result==10);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute(&source);
}

fn bounded_fold(table: &mut Builder, key: u64, (lower, step, upper): (i64, i64, i64)) -> Owner {
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()));
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower,
            upper,
            step,
        }],
    };
    let at = span(1680);
    table.add_owner(
        identity(key),
        vec![integer, boolean],
        vec![solve::SolvePureCallOutput::result(real)],
        at,
        |b, inputs, outputs| {
            let seed = b.constant(solve::SolveValue::real(profile(), 0.0), at)?;
            let bound = b.load(inputs[0], at)?;
            let enabled = b.load(inputs[1], at)?;
            let tagged_bound = b.present_assigned_state(bound, at)?;
            let values = b.fold_while_assigned(
                domain,
                &[seed],
                (&[bound, enabled], &[tagged_bound]),
                at,
                |r, _, _, captures, binders, out| {
                    let bound = r.load(captures[0], at)?;
                    let enabled = r.load(captures[1], at)?;
                    let pass = r.load(binders[0], at)?;
                    let one = r.constant(solve::SolveValue::integer(profile(), 1).unwrap(), at)?;
                    let last = r.binary(Binary::Subtract, bound, one, at)?;
                    let proceed = if step > 0 {
                        r.compare(Compare::LessEqual, pass, last, at)?
                    } else {
                        r.compare(Compare::Less, last, pass, at)?
                    };
                    let disabled = r.constant(solve::SolveValue::boolean(false), at)?;
                    let test = r.select(enabled, proceed, disabled, at)?;
                    r.store(out[0], test, at)
                },
                |r, tags, carried, _, binders, out| {
                    let total = r.load(carried[0], at)?;
                    let pass = r.load(binders[0], at)?;
                    let append =
                        r.convert(solve::SolveConversionOperator::IntegerToReal, pass, at)?;
                    let ten = r.constant(solve::SolveValue::real(profile(), 10.0), at)?;
                    let shifted = r.binary(Binary::Multiply, total, ten, at)?;
                    let next = r.binary(Binary::Add, shifted, append, at)?;
                    let present = r.assigned_state_is_present(tags[0], at)?;
                    let published = r.select(present, next, total, at)?;
                    r.store(out[0], published, at)
                },
            )?;
            b.store(outputs[0], values[0], at)
        },
    )
}

#[test]
fn counted_fmi_fold_keeps_stride_order_and_eager_bound_failure() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        bounded_fold(table, 1680, (1, 2, 7))?;
        bounded_fold(table, 1681, (8, -3, 2))?;
        bounded_fold(table, 1682, (7, 2, 1))?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("counted_fold", EMIT).unwrap();
    let mut source = env
        .get_template("counted_fold")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert_eq!(source.matches("int64_t fold_bound =").count(), 2);
    source.push_str(
        r#"
int main(void) {
    double bound=6.0, enabled=1.0, result=-1.0;
    const double* args[]={&bound,&enabled};
    assert(rumoca_scalar_pure_0(args,&result,NULL)==0 && result==135.0);
    bound=100.0;
    assert(rumoca_scalar_pure_0(args,&result,NULL)==0 && result==1357.0);
    bound=3.0;
    assert(rumoca_scalar_pure_1(args,&result,NULL)==0 && result==85.0);
    enabled=0.0;
    assert(rumoca_scalar_pure_1(args,&result,NULL)==0 && result==0.0);
    result=-1.0;
    bound=-0x1p63;
    assert(rumoca_scalar_pure_0(args,&result,NULL)==1 && result==-1.0);
    assert(rumoca_scalar_pure_2(args,&result,NULL)==0 && result==0.0);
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
fn static_axis_uses_the_signed_binder_only_when_its_last_increment_fits() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        for (index, (lower, step, upper)) in [(8, -3, 2), (7, 2, 1), (i64::MAX, 1, i64::MAX)]
            .into_iter()
            .enumerate()
        {
            static_bound_fold(table, 1683 + index as u64, (lower, step, upper))?;
        }
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("static_axis", EMIT).unwrap();
    let mut source = env
        .get_template("static_axis")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert!(source.contains("for (; b0[0] >"));
    assert_eq!(source.matches("for (size_t i0=0;").count(), 2);
    source.push_str(
        r#"
int main(void) {
    double out=-1.0;
    assert(rumoca_scalar_pure_0(NULL,&out,NULL)==0 && out==852.0);
    assert(rumoca_scalar_pure_1(NULL,&out,NULL)==0 && out==0.0);
    assert(rumoca_scalar_pure_2(NULL,&out,NULL)==0 && out==0x1p63);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}

fn static_bound_fold(
    table: &mut Builder,
    key: u64,
    (lower, step, upper): (i64, i64, i64),
) -> Owner {
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower,
            upper,
            step,
        }],
    };
    let at = span(1683);
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()));
    table.add_owner(
        identity(key),
        vec![],
        vec![solve::SolvePureCallOutput::result(real)],
        at,
        |b, _, outputs| {
            let zero = b.constant(solve::SolveValue::real(profile(), 0.0), at)?;
            let values = b.fold(domain, &[zero], &[], at, |r, carried, _, binders, out| {
                let total = r.load(carried[0], at)?;
                let pass = r.load(binders[0], at)?;
                let pass = r.convert(solve::SolveConversionOperator::IntegerToReal, pass, at)?;
                let ten = r.constant(solve::SolveValue::real(profile(), 10.0), at)?;
                let shifted = r.binary(Binary::Multiply, total, ten, at)?;
                let next = r.binary(Binary::Add, shifted, pass, at)?;
                r.store(out[0], next, at)
            })?;
            b.store(outputs[0], values[0], at)
        },
    )
}
