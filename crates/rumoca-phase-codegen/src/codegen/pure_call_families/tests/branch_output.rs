//! A conditional arm builds its final call result in the conditional's
//! fresh destination instead of copying it there.
use super::*;

/// `values + values`, the call the true arm ends with.
fn add_double(
    table: &mut solve::SolvePureCallTableBuilder,
) -> Result<solve::SolvePureCallOwnerId, solve::SolveProgramConstructionError> {
    let at = span(20);
    table.add_owner(
        identity(20),
        vec![vector()],
        vec![solve::SolvePureCallOutput::result(vector())],
        at,
        |b, inputs, outputs| {
            let values = b.load(inputs[0], at)?;
            let doubled = b.binary(solve::SolveBinaryOperator::Add, values, values, at)?;
            b.store(outputs[0], doubled, at)
        },
    )
}

/// `select ? double(values) : -values`, both arms also yielding `-values`,
/// then the parent negates each result it reads. `read_first` picks which
/// of the two conditional results the parent reads.
fn add_parent(
    table: &mut solve::SolvePureCallTableBuilder,
    double: solve::SolvePureCallOwnerId,
    id: u64,
    read_first: bool,
) -> Result<(), solve::SolveProgramConstructionError> {
    let at = span(21);
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    table.add_owner(
        identity(id),
        vec![vector(), boolean],
        vec![solve::SolvePureCallOutput::result(vector())],
        at,
        |b, inputs, outputs| {
            let values = b.load(inputs[0], at)?;
            let select = b.load(inputs[1], at)?;
            let results = b.conditional(
                select,
                &[values],
                vec![vector(), vector()],
                at,
                |arm, inputs, outputs| {
                    let values = arm.load(inputs[0], at)?;
                    let negated = arm.unary(solve::SolveUnaryOperator::Negate, values, at)?;
                    let doubled = arm.call(double, &[values], at)?;
                    arm.store(outputs[0], doubled[0], at)?;
                    arm.store(outputs[1], negated, at)
                },
                |arm, inputs, outputs| {
                    let values = arm.load(inputs[0], at)?;
                    let negated = arm.unary(solve::SolveUnaryOperator::Negate, values, at)?;
                    arm.store(outputs[0], negated, at)?;
                    arm.store(outputs[1], negated, at)
                },
            )?;
            let read = results[usize::from(!read_first)];
            let result = b.unary(solve::SolveUnaryOperator::Negate, read, at)?;
            b.store(outputs[0], result, at)
        },
    )?;
    Ok(())
}

#[test]
fn a_conditional_arm_builds_its_call_result_in_the_fresh_destination() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let double = add_double(table)?;
        add_parent(table, double, 21, true)?;
        add_parent(table, double, 22, false)
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let mut source = emit(&families);
    let arm = |owner: usize| {
        let name = format!("rumoca_pure_{owner}_region_");
        let start = source
            .find(&format!("static RMC_ALWAYS_INLINE int {name}"))
            .unwrap_or_else(|| panic!("no arm of owner {owner}:\n{source}"));
        let body = &source[start..];
        body[..body.find("\n}\n").unwrap()].to_owned()
    };
    // The parent reads only the call's result: the arm builds it in out[0] and
    // copies nothing.
    let forwarded = arm(1);
    assert!(
        forwarded.contains("rumoca_pure_0((const void*[]){ r") && forwarded.contains("{ out[0], }"),
        "{forwarded}"
    );
    assert!(
        !forwarded.contains("memcpy(RMC_TYPED_OUTPUT(out["),
        "{forwarded}"
    );
    // The parent reads only the other result, so out[0] is NULL: the call keeps
    // its own destination.
    let unread = arm(2);
    assert!(!unread.contains("{ out[0], }"), "{unread}");
    source.push_str(
        r#"
int main(void) {
    double values[]={2,3,5}, result[3];
    bool select=true;
    const void* in[]={values,&select};
    void* out[]={result};
    assert(rumoca_pure_1(in,out,NULL)==0);
    assert(memcmp(result,(double[]){-4,-6,-10},sizeof(result))==0);
    select=false;
    assert(rumoca_pure_1(in,out,NULL)==0);
    assert(memcmp(result,values,sizeof(result))==0);
    select=true;
    assert(rumoca_pure_2(in,out,NULL)==0);
    assert(memcmp(result,values,sizeof(result))==0);
    return 0;
}
"#,
    );
    super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2", "-Wrestrict"]);
}

fn emit(families: &PureCallFamilies) -> String {
    let mut env = crate::codegen::create_environment();
    env.add_template("branch_output", EMIT).unwrap();
    env.get_template("branch_output")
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
