use super::*;

fn update_and_project(table: &mut Builder, snapshot: bool) -> Owner {
    let scalar = solve::SolveScalarType::real(profile());
    let vector = solve::SolveValueType::tensor(scalar, vec![8]).unwrap();
    table.add_owner(
        identity(if snapshot { 1642 } else { 1630 }),
        vec![vector.clone()],
        vec![solve::SolvePureCallOutput::result(vector)],
        span(1630),
        |builder, inputs, outputs| {
            let input = builder.load(inputs[0], span(1631))?;
            let result = builder.fold(
                domain(1, 2),
                &[input],
                &[],
                span(1632),
                |b, carries, _, binder, out| {
                    let old = b.load(carries[0], span(1633))?;
                    let saved = if snapshot {
                        Some(b.project_slice(old, vec![0], vec![2], span(1643))?)
                    } else {
                        None
                    };
                    let index = b.load(binder[0], span(1634))?;
                    let value = b.project_element_dynamic(old, &[index], span(1635))?;
                    let negated = b.unary(solve::SolveUnaryOperator::Negate, value, span(1636))?;
                    let first = b.update_element(old, negated, &[index], span(1637))?;
                    let head = match saved {
                        Some(head) => head,
                        None => b.project_slice(first, vec![0], vec![1], span(1638))?,
                    };
                    let second = b.update_slice(first, head, vec![6], span(1639))?;
                    b.store(out[0], second, span(1640))
                },
            )?;
            builder.store(outputs[0], result[0], span(1641))
        },
    )
}

#[test]
fn private_fold_slices_preserve_the_version_captured_at_their_definition() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        update_and_project(table, false)?;
        update_and_project(table, true)?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("consume_update_with_read", EMIT).unwrap();
    let mut source = env
        .get_template("consume_update_with_read")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    assert_eq!(source.matches("=(double*)out[0]; (void)r").count(), 4);
    source.push_str(
        r#"
int main(void) {
    double input[]={2,3,5,7,11,13,17,19}, out[8];
    const double* args[]={input};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(memcmp(out,(double[]){-2,-3,5,7,11,13,-2,19},sizeof(out))==0);
    assert(rumoca_scalar_pure_1(args,out,NULL)==0);
    assert(memcmp(out,(double[]){-2,-3,5,7,11,13,-2,3},sizeof(out))==0);
    assert(memcmp(input,(double[]){2,3,5,7,11,13,17,19},sizeof(input))==0);
    return 0;
}
"#,
    );
    super::super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
