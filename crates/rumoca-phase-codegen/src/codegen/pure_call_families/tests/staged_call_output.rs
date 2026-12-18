use super::*;

fn add_parent(
    table: &mut solve::SolvePureCallTableBuilder,
    child: solve::SolvePureCallOwnerId,
    id: u64,
    late_check: bool,
    forward_input: bool,
) -> Result<(), solve::SolveProgramConstructionError> {
    let at = span(1);
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    table.add_owner(
        identity(id),
        vec![vector(), integer],
        vec![solve::SolvePureCallOutput::result(vector()); 2],
        at,
        |b, inputs, outputs| {
            let value = b.load(inputs[0], at)?;
            let index = b.load(inputs[1], at)?;
            let result = b.call(child, &[value, index], at)?;
            if late_check {
                b.project_element_dynamic(value, &[index], at)?;
            }
            let second = if forward_input { value } else { result[0] };
            b.store(outputs[0], result[1], at)?;
            b.store(outputs[1], second, at)
        },
    )?;
    Ok(())
}

fn table() -> solve::SolvePureCallTable {
    let at = span(1);
    solve::SolvePureCallTable::construct(profile(), |table| {
        let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
        let inputs = vec![vector(), integer];
        let outputs = vec![solve::SolvePureCallOutput::result(vector()); 2];
        let child = table.add_owner(identity(1), inputs, outputs, at, |b, inputs, outputs| {
            let value = b.load(inputs[0], at)?;
            let index = b.load(inputs[1], at)?;
            let negated = b.unary(solve::SolveUnaryOperator::Negate, value, at)?;
            b.store(outputs[0], value, at)?;
            b.store(outputs[1], negated, at)?;
            b.project_element_dynamic(value, &[index], at)?;
            Ok(())
        })?;
        for (id, late_check, forward_input) in
            [(2, false, false), (3, true, false), (4, false, true)]
        {
            add_parent(table, child, id, late_check, forward_input)?;
        }
        Ok(())
    })
    .unwrap()
}

#[test]
fn forwards_one_staged_result_with_nullable_and_aliased_outputs() {
    let table = table();
    let mut families = PureCallFamilies::new(&table).unwrap();
    let _frames = families
        .link_demands(
            &table,
            [(1, false, false, vec![false, true])],
            Default::default(),
        )
        .unwrap();
    let owners = families.owners();
    assert_eq!(owners[1]["staged_call_output"]["child_output"], 1);
    assert!(owners[2].get("staged_call_output").is_none());
    assert!(owners[3].get("staged_call_output").is_none());
    let omitted = owners
        .iter()
        .find(|owner| owner["symbol"] == "1_reads_1")
        .unwrap();
    assert!(omitted.get("staged_call_output").is_none());

    let mut source = emit(&families);
    assert!(source.contains("r2,out[0],"), "{source}");
    source.push_str(
        r#"
int main(void) {
    double input[]={2,3,5}, result[]={7,11,13};
    int64_t index=1;
    const void* in[]={input,&index};
    void* out[]={input,result};
    assert(rumoca_pure_1(in,out,NULL)==0);
    assert(memcmp(input,(double[]){-2,-3,-5},sizeof(input))==0);
    assert(memcmp(result,(double[]){2,3,5},sizeof(result))==0);
    out[0]=NULL;
    assert(rumoca_pure_1(in,out,NULL)==0);
    assert(memcmp(result,input,sizeof(result))==0);
    out[0]=result;
    assert(rumoca_pure_1(in,out,NULL)==0);
    assert(memcmp(result,input,sizeof(result))==0);
    out[0]=input;
    index=4;
    assert(rumoca_pure_1(in,out,NULL)==1);
    assert(memcmp(input,(double[]){-2,-3,-5},sizeof(input))==0);
    assert(memcmp(result,input,sizeof(result))==0);
    index=1;
    assert(rumoca_pure_3(in,out,NULL)==0);
    assert(memcmp(input,(double[]){2,3,5},sizeof(input))==0);
    assert(memcmp(result,(double[]){-2,-3,-5},sizeof(result))==0);
    return 0;
}
"#,
    );
    super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2", "-Wrestrict"]);
}

fn add_branch_owner(
    table: &mut solve::SolvePureCallTableBuilder,
    late_fault: bool,
) -> Result<(), solve::SolveProgramConstructionError> {
    let at = span(10);
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    table.add_owner(
        identity(10 + u64::from(late_fault)),
        vec![vector(), integer, boolean.clone()],
        vec![
            solve::SolvePureCallOutput::result(vector()),
            solve::SolvePureCallOutput::result(boolean),
        ],
        at,
        |b, inputs, outputs| {
            let values = b.load(inputs[0], at)?;
            let index = b.load(inputs[1], at)?;
            let select = b.load(inputs[2], at)?;
            let result = b.conditional(
                select,
                &[values, index],
                vec![vector()],
                at,
                |arm, inputs, outputs| {
                    let values = arm.load(inputs[0], at)?;
                    let index = arm.load(inputs[1], at)?;
                    let first = arm.project_element(values, vec![0], at)?;
                    let updated = arm.update_element(values, first, &[index], at)?;
                    arm.store(outputs[0], updated, at)
                },
                |arm, inputs, outputs| {
                    let values = arm.load(inputs[0], at)?;
                    arm.store(outputs[0], values, at)
                },
            )?;
            b.store(outputs[0], result[0], at)?;
            if late_fault {
                b.project_element_dynamic(values, &[index], at)?;
            }
            let complete = b.constant(solve::SolveValue::boolean(true), at)?;
            b.store(outputs[1], complete, at)
        },
    )?;
    Ok(())
}

#[test]
fn a_final_branch_forwards_into_nullable_and_aliased_outputs() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        add_branch_owner(table, false)?;
        add_branch_owner(table, true)
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    assert_eq!(
        families.owners()[0]["staged_call_output"]["child_output"],
        0
    );
    assert!(families.owners()[1].get("staged_call_output").is_none());
    let mut source = emit(&families);
    assert!(source.contains("{ out[0], },"), "{source}");
    source.push_str(
        r#"
int main(void) {
    double values[]={2,3,5,7};
    int64_t index=2;
    bool select=true, complete=false;
    const void* in[]={values,&index,&select};
    void* out[]={values,&complete};
    assert(rumoca_pure_0(in,out,NULL)==0 && complete);
    assert(memcmp(values,(double[]){2,2,5,7},sizeof(values))==0);
    out[0]=values+1;
    select=false;
    assert(rumoca_pure_0(in,out,NULL)==0 && complete);
    assert(memcmp(values,(double[]){2,2,2,5},sizeof(values))==0);
    out[0]=NULL;
    assert(rumoca_pure_0(in,out,NULL)==0 && complete);
    index=4;
    select=true;
    complete=false;
    out[0]=values;
    assert(rumoca_pure_0(in,out,NULL)==1 && !complete);
    select=false;
    assert(rumoca_pure_1(in,out,NULL)==1 && !complete);
    assert(memcmp(values,(double[]){2,2,2,5},sizeof(values))==0);
    return 0;
}
"#,
    );
    super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2", "-Wrestrict"]);
}

fn emit(families: &PureCallFamilies) -> String {
    let mut env = crate::codegen::create_environment();
    env.add_template("staged_call_output", EMIT).unwrap();
    env.get_template("staged_call_output")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap()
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
"#;
