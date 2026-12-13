use super::*;

fn types() -> Vec<solve::SolveValueType> {
    vec![
        solve::SolveValueType::scalar(solve::SolveScalarType::real(profile())),
        vector(),
        solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
        solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile())),
        solve::SolveValueType::scalar(solve::SolveScalarType::real(profile())),
    ]
}

fn leaf(table: &mut Builder) -> Owner {
    let arguments = types();
    let results = arguments[..2].to_vec();
    table.add_owner(
        identity(1),
        arguments,
        results
            .iter()
            .cloned()
            .map(solve::SolvePureCallOutput::result)
            .collect(),
        span(1),
        |b, inputs, outputs| {
            let x = b.load(inputs[0], span(2))?;
            let bulk = b.load(inputs[1], span(3))?;
            let guard = b.load(inputs[2], span(4))?;
            let index = b.load(inputs[3], span(5))?;
            let extra = b.load(inputs[4], span(5))?;
            let selected = b.conditional(
                guard,
                &[x, bulk, index, extra],
                results,
                span(6),
                |arm, captures, out| {
                    let x = arm.load(captures[0], span(7))?;
                    let bulk = arm.load(captures[1], span(8))?;
                    let index = arm.load(captures[2], span(9))?;
                    // This subscript must still fault when its result is unread.
                    let picked = arm.project_element_dynamic(bulk, &[index], span(10))?;
                    let extra = arm.load(captures[3], span(10))?;
                    let many =
                        arm.construct_aggregate(&[picked, extra, picked], vec![3], span(11))?;
                    arm.store(out[0], x, span(12))?;
                    arm.store(out[1], many, span(13))
                },
                |arm, captures, out| {
                    let x = arm.load(captures[0], span(14))?;
                    let bulk = arm.load(captures[1], span(15))?;
                    let values = arm.unary(solve::SolveUnaryOperator::Negate, bulk, span(16))?;
                    arm.store(out[0], x, span(17))?;
                    arm.store(out[1], values, span(18))
                },
            )?;
            b.store(outputs[0], selected[0], span(19))?;
            b.store(outputs[1], selected[1], span(20))
        },
    )
}

fn caller(
    table: &mut Builder,
    callee: solve::SolvePureCallOwnerId,
    outputs: usize,
    id: u64,
    guard: Option<bool>,
) -> Owner {
    let arguments = types();
    table.add_owner(
        identity(id),
        arguments.clone(),
        arguments
            .into_iter()
            .take(outputs)
            .map(solve::SolvePureCallOutput::result)
            .collect(),
        span(30),
        |b, inputs, destinations| {
            let values = inputs
                .iter()
                .enumerate()
                .map(|(index, &input)| match guard.filter(|_| index == 2) {
                    Some(value) => b.constant(solve::SolveValue::boolean(value), span(31)),
                    None => b.load(input, span(31)),
                })
                .collect::<Result<Vec<_>, _>>()?;
            let results = b.call(callee, &values, span(32))?;
            for (&destination, &result) in destinations.iter().zip(&results) {
                b.store(destination, result, span(33))?;
            }
            Ok(())
        },
    )
}

#[test]
fn linked_typed_entries_prune_nested_results_and_keep_executed_faults() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let leaf = leaf(table)?;
        let middle = caller(table, leaf, 2, 2, None)?;
        caller(table, middle, 1, 3, None)?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let find = |symbol| {
        families
            .owners()
            .iter()
            .find(|owner| owner["symbol"].as_str() == Some(symbol))
            .unwrap()
    };
    let middle = find("1_reads_0");
    assert_eq!(middle["typed_only"], true);
    let call = &operation(middle, "call")["operation"];
    assert_eq!(call["callee_symbol"], "0_reads_0");
    assert_eq!(call["unread_outputs"], serde_json::json!([false, true]));

    let leaf = find("0_reads_0");
    let conditional = operation(leaf, "conditional");
    assert_eq!(
        conditional["operation"]["unused_captures"],
        serde_json::json!([false, false, false, true])
    );
    let branch = &conditional["operation"]["if_false"]["body"];
    assert!(
        branch["operations"]
            .as_array()
            .unwrap()
            .iter()
            .any(|op| op["operation"]["operation"] == "unary" && op["omitted"] == true)
    );
    let mut environment = super::super::super::create_environment();
    environment.add_template("nested_demand", CONTROL).unwrap();
    let source = environment
        .get_template("nested_demand")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(), directional => families.directional_value(),
        })
        .unwrap();
    assert!(!source.contains("int rumoca_scalar_pure_0_reads_0("));
    super::assertion_carrier::compile_and_execute(&source);
}

#[test]
fn constant_boolean_entries_keep_generic_calls_and_checked_faults() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let leaf = leaf(table)?;
        caller(table, leaf, 1, 2, Some(false))?;
        caller(table, leaf, 1, 3, Some(true))?;
        caller(table, leaf, 1, 4, None)?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let specialized_frames = families.specialized_host_frames();
    assert!(specialized_frames[0] > 0);
    assert!(
        table
            .host_workspace_bytes_with_specializations(&specialized_frames)
            .unwrap()
            >= table.host_workspace_bytes().unwrap()
    );
    for symbol in ["0_reads_0_b2_0", "0_reads_0_b2_1"] {
        let owner = families
            .owners()
            .iter()
            .find(|owner| owner["symbol"].as_str() == Some(symbol))
            .unwrap();
        let body = &owner["body"];
        assert!(body["storage"]["host_workspace"]["shared"].is_object());
        let branch = &operation(owner, "conditional")["operation"]["if_false"]["body"];
        assert!(branch["storage"]["host_workspace"]["isolated"].is_object());
    }
    let mut environment = super::super::super::create_environment();
    let (header, _) = CONTROL.split_once("int main(void)").unwrap();
    environment
        .add_template("constant_boolean", header)
        .unwrap();
    let mut source = environment
        .get_template("constant_boolean")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(), directional => families.directional_value(),
        })
        .unwrap();
    assert!(source.contains("rumoca_pure_0_reads_0_b2_0("));
    assert!(source.contains("rumoca_pure_0_reads_0_b2_1("));
    assert!(!source.contains("int rumoca_scalar_pure_0_reads_0_b2_"));
    source.push_str(
        r#"
int main(void) {
    double x=-0.0, bulk[]={2,3,5}, guard=1, index=4, extra=17, value=99;
    const double* input[]={&x,bulk,&guard,&index,&extra};
    assert(rumoca_scalar_pure_1(input,&value,NULL)==0 && signbit(value));
    value=99;
    assert(rumoca_scalar_pure_2(input,&value,NULL)==1 && value==99);
    assert(rumoca_scalar_pure_3(input,&value,NULL)==1 && value==99);
    guard=0;
    assert(rumoca_scalar_pure_3(input,&value,NULL)==0 && signbit(value));
    index=2;
    assert(rumoca_scalar_pure_2(input,&value,NULL)==0 && signbit(value));
    return 0;
}
"#,
    );
    super::assertion_carrier::compile_and_execute(&source);
    super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-DRMC_CUDA_NUMERIC_LANE"],
    );
}

fn operation<'a>(owner: &'a Json, kind: &str) -> &'a Json {
    owner["body"]["operations"]
        .as_array()
        .unwrap()
        .iter()
        .find(|item| item["operation"]["operation"] == kind)
        .unwrap()
}

const CONTROL: &str = r#"{% from "fmi-typed-functions.jinja" import functions, function_prototypes %}
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
#include <stddef.h>
#include <string.h>
#include <math.h>
#define RMC_API
typedef struct ModelInstance ModelInstance;
{{ function_prototypes(table, directional) }}
{{ functions(table, directional) }}
int main(void) {
    double x=-0.0, bulk[]={2,3,5}, guard=0, index=4, extra=17, value=99, full[4];
    const double* input[]={&x,bulk,&guard,&index,&extra};
    assert(rumoca_scalar_pure_2(input,&value,NULL)==0 && signbit(value));
    assert(rumoca_scalar_pure_1(input,full,NULL)==0 && full[3]==-5);
    guard=1; value=99;
    assert(rumoca_scalar_pure_2(input,&value,NULL)==1 && value==99);
    index=2;
    assert(rumoca_scalar_pure_2(input,&value,NULL)==0 && signbit(value));
    assert(rumoca_scalar_pure_1(input,full,NULL)==0 && full[2]==17 && full[3]==3);

    double dx=7, dbulk[]={11,13,17}, tangent[2];
    const double* directional_input[]={&x,&dx,bulk,dbulk,&guard,&index,&extra,&dx};
    assert(rumoca_scalar_pure_directional_2(directional_input,tangent,NULL)==0);
    assert(signbit(tangent[0]) && tangent[1]==7);
    return 0;
}
"#;
