use super::*;

fn table() -> solve::SolvePureCallTable {
    solve::SolvePureCallTable::construct(profile(), |table| {
        let at = span(430);
        let scaled = table.add_owner(
            identity(430),
            vec![vector()],
            vec![solve::SolvePureCallOutput::result(vector())],
            at,
            |b, inputs, outputs| {
                let values = b.load(inputs[0], at)?;
                let scaled = b.unary(solve::SolveUnaryOperator::Negate, values, at)?;
                b.store(outputs[0], scaled, at)
            },
        )?;
        let chosen = add_choice(table)?;
        add_parent(table, scaled, chosen, false)?;
        add_parent(table, scaled, chosen, true)
    })
    .unwrap()
}

fn add_choice(table: &mut Builder) -> Owner {
    let at = span(431);
    let flag = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let index = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    table.add_owner(
        identity(431),
        vec![vector(), flag, index],
        vec![solve::SolvePureCallOutput::result(vector())],
        at,
        |b, inputs, outputs| {
            let array = b.load(inputs[0], at)?;
            let modify = b.load(inputs[1], at)?;
            let index = b.load(inputs[2], at)?;
            let negated = b.unary(solve::SolveUnaryOperator::Negate, array, at)?;
            let result = b.select(modify, negated, array, at)?;
            b.project_element_dynamic(array, &[index], at)?;
            b.store(outputs[0], result, at)
        },
    )
}

fn add_parent(
    table: &mut Builder,
    scaled: solve::SolvePureCallOwnerId,
    chosen: solve::SolvePureCallOwnerId,
    dynamic: bool,
) -> Result<(), solve::SolveProgramConstructionError> {
    let at = span(432);
    let flag = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let index = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    table.add_owner(
        identity(432 + u64::from(dynamic)),
        vec![vector(), flag.clone(), flag, index],
        vec![solve::SolvePureCallOutput::result(vector()); 2],
        at,
        |b, inputs, outputs| {
            let array = b.load(inputs[0], at)?;
            let choose = b.load(inputs[1], at)?;
            let modify = if dynamic {
                b.load(inputs[2], at)?
            } else {
                b.constant(solve::SolveValue::boolean(false), at)?
            };
            let index = b.load(inputs[3], at)?;
            let base = b.call(scaled, &[array], at)?[0];
            let factor = b.conditional(
                choose,
                &[base, modify, index],
                vec![vector()],
                at,
                |arm, inputs, outputs| {
                    let array = arm.load(inputs[0], at)?;
                    let modify = arm.load(inputs[1], at)?;
                    let index = arm.load(inputs[2], at)?;
                    let result = arm.call(chosen, &[array, modify, index], at)?;
                    arm.store(outputs[0], result[0], at)
                },
                |arm, inputs, outputs| {
                    let array = arm.load(inputs[0], at)?;
                    arm.store(outputs[0], array, at)
                },
            )?;
            b.store(outputs[0], factor[0], at)?;
            b.store(outputs[1], base, at)
        },
    )?;
    Ok(())
}

#[test]
fn constant_capture_reuses_the_result_and_preserves_faults() {
    let table = table();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let owners = families.owners();
    assert!(
        owners[2]["body"]["identity_aliases"].is_object(),
        "{}",
        owners[2]
    );
    assert!(owners[3]["body"]["identity_aliases"].is_null());

    let mut environment = crate::codegen::create_environment();
    environment.add_template("identity_results", EMIT).unwrap();
    let source = environment
        .get_template("identity_results")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2"]);
}

const EMIT: &str = r#"{% from "fmi-typed-functions.jinja" import functions, function_prototypes %}
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
#include <stddef.h>
#include <string.h>
#include <math.h>
#define RMC_API
typedef struct ModelInstance ModelInstance;
{{ function_prototypes(table) }}
{{ functions(table) }}

int main(void) {
    double input[] = {3,-5,0.0};
    double factor[] = {8,8,8}, base[] = {9,9,9};
    const double expected[] = {-3,5,-0.0};
    bool choose = true, modify = true;
    int64_t index = 1;
    const void* in[] = {input,&choose,&modify,&index};
    void* out[] = {factor,base};

    assert(rumoca_pure_2(in,out,NULL) == 0);
    assert(memcmp(expected,factor,sizeof(factor)) == 0);
    assert(memcmp(expected,base,sizeof(base)) == 0);
    assert(rumoca_pure_3(in,out,NULL) == 0);
    assert(memcmp(input,factor,sizeof(factor)) == 0);
    assert(memcmp(expected,base,sizeof(base)) == 0);
    index = 4;
    assert(rumoca_pure_2(in,out,NULL) == 1);
    assert(memcmp(input,factor,sizeof(factor)) == 0);
    assert(memcmp(expected,base,sizeof(base)) == 0);
    choose = false;
    assert(rumoca_pure_2(in,out,NULL) == 0);
    assert(memcmp(expected,factor,sizeof(factor)) == 0);
}
"#;
