use super::*;

fn table() -> solve::SolvePureCallTable {
    let at = span(1);
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()));
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![boolean.clone(), boolean, real.clone(), real.clone()],
            vec![solve::SolvePureCallOutput::result(real); 3],
            at,
            |builder, inputs, outputs| {
                let first_guard = builder.load(inputs[0], at)?;
                let second_guard = builder.load(inputs[1], at)?;
                let x = builder.load(inputs[2], at)?;
                let y = builder.load(inputs[3], at)?;
                let first = builder.select(first_guard, x, y, at)?;
                let second = builder.select(first_guard, y, first, at)?;
                let third = builder.select(second_guard, first, second, at)?;
                for (output, value) in outputs.iter().zip([first, second, third]) {
                    builder.store(*output, value, at)?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn shared_scalar_selections_emit_one_branch_and_preserve_selection_order() {
    let table = table();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("shared_selections", EMIT).unwrap();
    let mut source = env
        .get_template("shared_selections")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value(), device => false })
        .unwrap();
    assert_eq!(source.matches("if (r0[0]) {").count(), 1, "{source}");
    assert!(source.contains("(r1[0] ?"), "{source}");
    source.push_str(
        r#"
int main(void) {
    bool first=false, second=false;
    double x=-0.0, y=5.0, result[3];
    const void* inputs[]={&first,&second,&x,&y};
    void* outputs[]={&result[0],&result[1],&result[2]};
    assert(rumoca_pure_0(inputs,outputs,NULL)==0);
    assert(result[0]==5.0 && result[1]==5.0 && result[2]==5.0);
    first=true;
    assert(rumoca_pure_0(inputs,outputs,NULL)==0);
    assert(result[0]==0.0 && signbit(result[0]) && result[1]==5.0 && result[2]==5.0);
    second=true;
    assert(rumoca_pure_0(inputs,outputs,NULL)==0);
    assert(result[2]==0.0 && signbit(result[2]));
    return 0;
}
"#,
    );
    super::assertion_carrier::compile_and_execute(&source);
}

#[test]
fn cuda_tensor_selection_selects_values_within_the_checked_extent() {
    let at = span(1);
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let vector =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(profile()), vec![3]).unwrap();
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![boolean, vector.clone(), vector.clone()],
            vec![solve::SolvePureCallOutput::result(vector)],
            at,
            |builder, inputs, outputs| {
                let guard = builder.load(inputs[0], at)?;
                let left = builder.load(inputs[1], at)?;
                let right = builder.load(inputs[2], at)?;
                let selected = builder.select(guard, left, right, at)?;
                builder.store(outputs[0], selected, at)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("cuda_selection", EMIT).unwrap();
    let source = env
        .get_template("cuda_selection")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value(), device => true })
        .unwrap();
    assert!(
        source.contains("for (size_t k=0; k<3; ++k) {\nr3[k] = r0[0] ? r1[k] : r2[k];"),
        "{source}"
    );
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
{{ function_prototypes(table, device=device) }}
{{ functions(table, device=device) }}
"#;
