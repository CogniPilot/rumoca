use super::*;
use solve::SolveIntegerDeployment;

fn lookup_tables() -> solve::SolvePureCallTable {
    let arithmetic = profile();
    let int = solve::SolveValueType::scalar(solve::SolveScalarType::integer(arithmetic));
    let at = span(1800);
    solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(1800),
            vec![int.clone()],
            vec![solve::SolvePureCallOutput::result(int); 4],
            at,
            |b, inputs, outputs| {
                let index = b.load(inputs[0], at)?;
                let first =
                    b.constant(solve::SolveValue::integer(arithmetic, -128).unwrap(), at)?;
                let filled = b.fill(first, vec![2], at)?;
                let result = b.project_element_dynamic(filled, &[index], at)?;
                b.store(outputs[0], result, at)?;
                for (&output, (low, high)) in
                    outputs[1..]
                        .iter()
                        .zip([(-32768, 128), (-32769, 32768), (i64::MIN, i64::MAX)])
                {
                    let low =
                        b.constant(solve::SolveValue::integer(arithmetic, low).unwrap(), at)?;
                    let high =
                        b.constant(solve::SolveValue::integer(arithmetic, high).unwrap(), at)?;
                    let values = b.construct_aggregate(&[low, high], vec![2], at)?;
                    let result = b.project_element_dynamic(values, &[index], at)?;
                    b.store(output, result, at)?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn packed_tensors_sign_extend_through_the_wide_abi() {
    let table = lookup_tables();
    let mut env = crate::codegen::create_environment();
    env.add_template("integer_storage", EMIT).unwrap();
    for (deployment, expected) in [
        (SolveIntegerDeployment::Wide, [0, 0, 0]),
        (SolveIntegerDeployment::Word, [0, 0, 3]),
        (SolveIntegerDeployment::Compact, [1, 1, 1]),
    ] {
        let mut families = PureCallFamilies::new(&table).unwrap();
        families.integer_deployment = deployment;
        families
            .link_demands(&table, [], Default::default())
            .unwrap();
        let mut source = env
            .get_template("integer_storage")
            .unwrap()
            .render(minijinja::context! {table => families.owners_value()})
            .unwrap();
        for (declaration, count) in ["int8_t r", "int16_t r", "int32_t r"]
            .into_iter()
            .zip(expected)
        {
            assert_eq!(source.matches(declaration).count(), count, "{source}");
        }
        source.push_str(
            r#"
int main(void) {
    int64_t index=1, out[4]={0};
    const void* in[]={&index};
    void* outputs[]={out,out+1,out+2,out+3};
    assert(rumoca_pure_0(in,outputs,NULL)==0);
    assert(out[0]==-128 && out[1]==-32768 && out[2]==-32769 && out[3]==INT64_MIN);
    index=2;
    assert(rumoca_pure_0(in,outputs,NULL)==0);
    assert(out[0]==-128 && out[1]==128 && out[2]==32768 && out[3]==INT64_MAX);
    index=3;
    assert(rumoca_pure_0(in,outputs,NULL)==1);
    assert(out[0]==-128 && out[1]==128 && out[2]==32768 && out[3]==INT64_MAX);
    return 0;
}
"#,
        );
        super::super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
    }
}
