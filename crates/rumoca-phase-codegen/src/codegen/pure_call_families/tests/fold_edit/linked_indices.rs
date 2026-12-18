use super::*;
use solve::SolveBinaryOperator as Binary;

fn index_calls() -> solve::SolvePureCallTable {
    let int = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let real = solve::SolveScalarType::real(profile());
    let vector = solve::SolveValueType::tensor(real, vec![5]).unwrap();
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: 3,
            step: 1,
        }],
    };
    let at = span(1720);
    solve::SolvePureCallTable::construct(profile(), |table| {
        let next = table.add_owner(
            identity(1720),
            vec![int.clone()],
            vec![solve::SolvePureCallOutput::result(int.clone())],
            at,
            |b, inputs, out| {
                let x = b.load(inputs[0], at)?;
                let one = b.constant(solve::SolveValue::integer(profile(), 1).unwrap(), at)?;
                let shifted = b.binary(Binary::Add, x, one, at)?;
                b.store(out[0], shifted, at)
            },
        )?;
        table.add_owner(
            identity(1721),
            vec![vector, int],
            vec![solve::SolvePureCallOutput::result(
                solve::SolveValueType::scalar(real),
            )],
            at,
            |b, inputs, out| {
                let v = b.load(inputs[0], at)?;
                let x = b.load(inputs[1], at)?;
                let unknown = b.call(next, &[x], at)?[0];
                let initial = b.project_element_dynamic(v, &[unknown], at)?;
                let sums = b.fold(
                    domain,
                    &[initial],
                    &[v],
                    at,
                    |b, carry, captures, binders, out| {
                        let v = b.load(captures[0], at)?;
                        let sum = b.load(carry[0], at)?;
                        let i = b.load(binders[0], at)?;
                        let shifted = b.call(next, &[i], at)?[0];
                        let one =
                            b.constant(solve::SolveValue::integer(profile(), 1).unwrap(), at)?;
                        let index = b.binary(Binary::Add, shifted, one, at)?;
                        let element = b.project_element_dynamic(v, &[index], at)?;
                        let value = b.binary(Binary::Add, sum, element, at)?;
                        b.store(out[0], value, at)
                    },
                )?;
                b.store(out[0], sums[0], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn bounded_integer_return_only_proves_the_entered_call() {
    let table = index_calls();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families.integer_deployment = solve::SolveIntegerDeployment::Word;
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("indices", EMIT).unwrap();
    let mut source = env
        .get_template("indices")
        .unwrap()
        .render(minijinja::context! {table => families.owners_value()})
        .unwrap();
    assert_eq!(source.matches("[0]>5) return 1;").count(), 1);
    assert_eq!(source.matches("INT64_MAX-").count(), 1);
    assert_eq!(source.matches("(int32_t)(r").count(), 2);
    source.push_str(
        r#"
int main(void) {
    double data[]={1,2,4,8,16}, first=0, out=-1;
    const double *args[]={data,&first};
    assert(rumoca_scalar_pure_1(args,&out,NULL)==0 && out==29);
    first=4;
    assert(rumoca_scalar_pure_1(args,&out,NULL)==0 && out==44);
    first=5;
    assert(rumoca_scalar_pure_1(args,&out,NULL)==1 && out==44);
    first=-1;
    assert(rumoca_scalar_pure_1(args,&out,NULL)==1 && out==44);
    int64_t maximum=INT64_MAX, result=7;
    const void* in[]={&maximum};
    void* outputs[]={&result};
    assert(rumoca_pure_0(in,outputs,NULL)==1 && result==7);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
