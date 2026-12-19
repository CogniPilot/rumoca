//! SOLVE-C145 and SOLVE-C146: typed results built in private call destinations.
use super::*;

fn arguments() -> Vec<solve::SolveValueType> {
    vec![
        vector(),
        solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
    ]
}

/// Negates the elements of a fresh vector in place, consuming it as the carry.
fn negate_elements<'a>(
    b: &mut solve::TypedProgramBuilder<'a>,
    start: solve::ProgramRegister<'a>,
) -> Result<solve::ProgramRegister<'a>, solve::SolveProgramConstructionError> {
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
    let result = b.fold(
        domain,
        &[start],
        &[],
        span(50),
        |b, carried, _, binders, out| {
            let old = b.load(carried[0], span(51))?;
            let i = b.load(binders[0], span(52))?;
            let x = b.project_element_dynamic(old, &[i], span(53))?;
            let value = b.unary(solve::SolveUnaryOperator::Negate, x, span(54))?;
            let updated = b.update_element(old, value, &[i], span(55))?;
            b.store(out[0], updated, span(56))
        },
    )?;
    Ok(result[0])
}

/// Negates a vector once and twice, the second time through a call or an
/// in-place fold over a fresh negation, and checks one assertion whose
/// predicate is a diagnostic output no caller reads.
fn leaf(table: &mut Builder, negate: solve::SolvePureCallOwnerId, fold: bool) -> Owner {
    table.add_owner(
        identity(1),
        arguments(),
        vec![
            solve::SolvePureCallOutput::result(vector()),
            solve::SolvePureCallOutput::result(vector()),
            solve::SolvePureCallOutput::assertion_predicate_at_level(
                solve::SolveAssertionLevel::Error,
            ),
        ],
        span(1),
        |b, inputs, outputs| {
            let x = b.load(inputs[0], span(2))?;
            let valid = b.load(inputs[1], span(3))?;
            let assertion = b.assertion_output(2, span(4))?;
            b.check_assertion(assertion, valid, &[], span(4), |_, _, _| Ok(()))?;
            let negated = b.call(negate, &[x], span(5))?[0];
            let restored = if fold {
                let fresh = b.call(negate, &[x], span(6))?[0];
                negate_elements(b, fresh)?
            } else {
                b.call(negate, &[negated], span(6))?[0]
            };
            b.store(outputs[0], negated, span(7))?;
            b.store(outputs[1], restored, span(8))?;
            b.store(outputs[2], valid, span(9))
        },
    )
}

/// Calls `callee`, then publishes the sum and difference of its two results
/// (zero and twice the input), or forwards both results (the negated and the
/// restored input).
fn caller(
    table: &mut Builder,
    callee: solve::SolvePureCallOwnerId,
    id: u64,
    forward: bool,
) -> Owner {
    table.add_owner(
        identity(id),
        arguments(),
        vec![
            solve::SolvePureCallOutput::result(vector()),
            solve::SolvePureCallOutput::result(vector()),
        ],
        span(10),
        |b, inputs, outputs| {
            let x = b.load(inputs[0], span(11))?;
            let valid = b.load(inputs[1], span(12))?;
            let results = b.call(callee, &[x, valid], span(13))?;
            let (first, second) = if forward {
                (results[0], results[1])
            } else {
                let sum = b.binary(
                    solve::SolveBinaryOperator::Add,
                    results[0],
                    results[1],
                    span(14),
                )?;
                let difference = b.binary(
                    solve::SolveBinaryOperator::Subtract,
                    results[1],
                    results[0],
                    span(14),
                )?;
                (sum, difference)
            };
            b.store(outputs[0], first, span(15))?;
            b.store(outputs[1], second, span(16))
        },
    )
}

fn linked(forwarding_caller: bool, fold: bool) -> PureCallFamilies {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let negate = negation(table, 4, 40)?;
        let leaf = leaf(table, negate, fold)?;
        caller(table, leaf, 2, false)?;
        if forwarding_caller {
            caller(table, leaf, 3, true)?;
        }
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    families
        .link_demands(&table, [], Default::default())
        .unwrap();
    families
}

fn definition(families: &PureCallFamilies) -> &Json {
    families
        .owners()
        .iter()
        .find(|owner| owner["typed_only"] == true)
        .unwrap()
}

fn source(families: &PureCallFamilies) -> String {
    let mut environment = super::super::super::create_environment();
    environment
        .add_template("private_destinations", EMIT)
        .unwrap();
    environment
        .get_template("private_destinations")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(), directional => families.directional_value(),
        })
        .unwrap()
}

/// The body of the typed-only leaf definition.
fn leaf_body(source: &str) -> &str {
    let start = source
        .find("static int rumoca_pure_1_reads_0_1(const void* const in[], void* const out[], const RmcAssertionObserver* observer RMC_TYPED_FORMAL) {")
        .unwrap();
    let tail = &source[start..];
    let success = tail.find("\nreturn 0;\n").unwrap();
    let length = success + tail[success..].find("\n}\n").unwrap();
    &tail[..length]
}

#[test]
fn a_callee_reached_only_with_fresh_destinations_builds_results_in_place() {
    let families = linked(false, false);
    let leaf = definition(&families);
    assert_eq!(leaf["private_destinations"], true, "{leaf:#}");
    let mut source = source(&families);
    let body = leaf_body(&source);
    assert!(
        body.contains("#define r2 (*((double (*)[3])RMC_TYPED_OUTPUT(out[0], double)))"),
        "{body}"
    );
    assert!(!body.contains("memcpy"), "{body}");
    source.push_str(MAIN);
    super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2", "-Wrestrict"]);
}

#[test]
fn one_forwarding_caller_keeps_the_staged_interface() {
    let families = linked(true, false);
    assert!(definition(&families).get("private_destinations").is_none());
    let mut source = source(&families);
    let body = leaf_body(&source);
    assert!(body.contains("if (out[0]) memcpy"), "{body}");
    source.push_str(MAIN);
    super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict", "-DRMC_FORWARDING_CALLER"],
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
{{ function_prototypes(table, directional) }}
{{ functions(table, directional) }}
"#;

const MAIN: &str = r#"
int main(void) {
    double x[]={1,2,3}, valid=1, result[6];
    const double* input[]={x,&valid};
    assert(rumoca_scalar_pure_2(input,result,NULL)==0);
    assert(memcmp(result,(double[]){0,0,0,2,4,6},sizeof(result))==0);
#ifdef RMC_FORWARDING_CALLER
    assert(rumoca_scalar_pure_3(input,result,NULL)==0);
    assert(memcmp(result,(double[]){-1,-2,-3,1,2,3},sizeof(result))==0);
#endif
    valid=0;
    assert(rumoca_scalar_pure_2(input,result,NULL)!=0);
    return 0;
}
"#;

#[test]
fn a_fold_result_builds_its_consumed_carry_in_the_private_destination() {
    let families = linked(false, true);
    let mut source = source(&families);
    let body = leaf_body(&source);
    // The fresh negation, the fold's consumed carry, is the second output.
    assert!(
        body.contains("#define r3 (*((double (*)[3])RMC_TYPED_OUTPUT(out[1], double)))"),
        "{body}"
    );
    assert!(body.contains("#define r4 r3"), "{body}");
    assert!(!body.contains("if (out["), "{body}");
    source.push_str(MAIN);
    super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2", "-Wrestrict"]);
}
