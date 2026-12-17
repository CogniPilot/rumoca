use super::*;

fn table() -> solve::SolvePureCallTable {
    let at = span(1);
    solve::SolvePureCallTable::construct(profile(), |table| {
        let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
        let inputs = vec![vector(), integer];
        let outputs = vec![solve::SolvePureCallOutput::result(vector()); 2];
        let child = table.add_owner(
            identity(1),
            inputs.clone(),
            outputs.clone(),
            at,
            |b, inputs, outputs| {
                let value = b.load(inputs[0], at)?;
                let index = b.load(inputs[1], at)?;
                let negated = b.unary(solve::SolveUnaryOperator::Negate, value, at)?;
                b.store(outputs[0], value, at)?;
                b.store(outputs[1], negated, at)?;
                b.project_element_dynamic(value, &[index], at)?;
                Ok(())
            },
        )?;
        for (id, late_check, forward_input) in
            [(2, false, false), (3, true, false), (4, false, true)]
        {
            table.add_owner(
                identity(id),
                inputs.clone(),
                outputs.clone(),
                at,
                |b, inputs, outputs| {
                    let value = b.load(inputs[0], at)?;
                    let index = b.load(inputs[1], at)?;
                    let result = b.call(child, &[value, index], at)?;
                    if late_check {
                        b.project_element_dynamic(value, &[index], at)?;
                    }
                    b.store(outputs[0], result[1], at)?;
                    b.store(
                        outputs[1],
                        if forward_input { value } else { result[0] },
                        at,
                    )
                },
            )?;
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

    let mut env = crate::codegen::create_environment();
    env.add_template("staged_call_output", EMIT).unwrap();
    let mut source = env
        .get_template("staged_call_output")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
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
