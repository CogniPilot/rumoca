//! SOLVE-C145: a callee whose caller leaves a result unread still builds the
//! results it reads in the caller's destinations.
use super::*;

/// `n = negate(x)`; output 0 is `negate(n)` (read, computed from the unread
/// result), output 1 is `n` (unread by every caller), output 2 the predicate
/// of one checked assertion.
fn leaf(table: &mut Builder, negate: solve::SolvePureCallOwnerId) -> Owner {
    table.add_owner(
        identity(1),
        vec![
            vector(),
            solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
        ],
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
            let restored = b.call(negate, &[negated], span(6))?[0];
            b.store(outputs[0], restored, span(7))?;
            b.store(outputs[1], negated, span(8))?;
            b.store(outputs[2], valid, span(9))
        },
    )
}

/// Reads only the leaf's first result: doubled (fresh destinations), or
/// forwarded to its own output (a destination the template prints into the
/// caller's output, so not private).
fn caller(
    table: &mut Builder,
    callee: solve::SolvePureCallOwnerId,
    id: u64,
    forward: bool,
) -> Owner {
    table.add_owner(
        identity(id),
        vec![
            vector(),
            solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
        ],
        vec![solve::SolvePureCallOutput::result(vector())],
        span(10),
        |b, inputs, outputs| {
            let x = b.load(inputs[0], span(11))?;
            let valid = b.load(inputs[1], span(12))?;
            let first = b.call(callee, &[x, valid], span(13))?[0];
            let result = if forward {
                first
            } else {
                b.binary(solve::SolveBinaryOperator::Add, first, first, span(14))?
            };
            b.store(outputs[0], result, span(15))
        },
    )
}

fn linked(forwarding_caller: bool) -> PureCallFamilies {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let negate = negation(table, 4, 40)?;
        let leaf = leaf(table, negate)?;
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

/// The leaf's definition for the demand that leaves its second result unread.
fn unread_definition(families: &PureCallFamilies) -> &Json {
    families
        .owners()
        .iter()
        .find(|owner| {
            owner["typed_only"] == true
                && owner["outputs"][1]["omitted"] == true
                && owner["outputs"][0]["omitted"].is_null()
        })
        .unwrap()
}

fn source(families: &PureCallFamilies) -> String {
    let mut environment = super::super::super::create_environment();
    environment.add_template("private_unread", EMIT).unwrap();
    environment
        .get_template("private_unread")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(), directional => families.directional_value(),
        })
        .unwrap()
}

/// The body of the leaf's specialized definition.
fn leaf_body<'a>(source: &'a str, families: &PureCallFamilies) -> &'a str {
    let symbol = unread_definition(families)["symbol"].as_str().unwrap();
    let start = source
        .find(&format!(
            "static int rumoca_pure_{symbol}(const void* const in[], void* const out[], const RmcAssertionObserver* observer RMC_TYPED_FORMAL) {{"
        ))
        .unwrap();
    let tail = &source[start..];
    let success = tail.find("\nreturn 0;\n").unwrap();
    let length = success + tail[success..].find("\n}\n").unwrap();
    &tail[..length]
}

#[test]
fn a_read_result_is_built_in_place_when_another_result_is_unread() {
    let families = linked(false);
    let leaf = unread_definition(&families);
    assert_eq!(leaf["private_destinations"], true, "{leaf:#}");
    let mut source = source(&families);
    let body = leaf_body(&source, &families);
    assert!(
        body.contains("[3])RMC_TYPED_OUTPUT(out[0], double)))"),
        "{body}"
    );
    // Neither result is copied: the read one is built in place and the
    // unread one, which the read one is computed from, stays in the frame.
    assert!(
        !body.contains("RMC_TYPED_OUTPUT(out[0], double), r"),
        "{body}"
    );
    assert!(!body.contains("out[1]"), "{body}");
    source.push_str(MAIN);
    super::assertion_carrier::compile_and_execute_with_flags(&source, &["-O2", "-Wrestrict"]);
}

#[test]
fn a_forwarding_caller_keeps_the_staged_interface_with_a_result_unread() {
    let families = linked(true);
    let leaf = unread_definition(&families);
    assert!(leaf.get("private_destinations").is_none(), "{leaf:#}");
    let mut source = source(&families);
    let body = leaf_body(&source, &families);
    assert!(body.contains("if (out[0]) memcpy"), "{body}");
    source.push_str(MAIN);
    super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict", "-DRMC_FORWARDING_CALLER"],
    );
}

/// What makes an unread result safe to leave without an address: a typed
/// owner never loads its own output slot, so demand drops every unread
/// result's slot and kills its store. A body that would load one back is
/// refused when the table is built.
#[test]
fn an_owner_that_loads_its_output_back_is_refused() {
    let refused = solve::SolvePureCallTable::construct(profile(), |table| {
        let negate = negation(table, 4, 40)?;
        table.add_owner(
            identity(1),
            vec![vector()],
            vec![
                solve::SolvePureCallOutput::result(vector()),
                solve::SolvePureCallOutput::result(vector()),
            ],
            span(1),
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span(2))?;
                let negated = b.call(negate, &[x], span(3))?[0];
                b.store(outputs[1], negated, span(4))?;
                let reloaded = b.load(outputs[1], span(5))?;
                let restored = b.call(negate, &[reloaded], span(6))?[0];
                b.store(outputs[0], restored, span(7))
            },
        )?;
        Ok(())
    });
    assert!(
        matches!(
            refused,
            Err(solve::SolveProgramConstructionError::IncompleteCallOutput { .. })
        ),
        "{refused:?}"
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
    double x[]={1,2,3}, valid=1, result[3];
    const double* input[]={x,&valid};
    assert(rumoca_scalar_pure_2(input,result,NULL)==0);
    assert(memcmp(result,(double[]){2,4,6},sizeof(result))==0);
#ifdef RMC_FORWARDING_CALLER
    assert(rumoca_scalar_pure_3(input,result,NULL)==0);
    assert(memcmp(result,(double[]){1,2,3},sizeof(result))==0);
#endif
    valid=0;
    assert(rumoca_scalar_pure_2(input,result,NULL)!=0);
    return 0;
}
"#;
