use super::*;
use std::sync::Arc;

fn render(table: solve::SolvePureCallTable, source: &str) -> Result<String, minijinja::Error> {
    // Forward-only deployment must still be able to request selected pullbacks.
    let model = Arc::new(solve::SolveModel {
        pure_calls: table,
        ..Default::default()
    });
    let families = PureCallFamilies::new_for_forms(&model.pure_calls, false, 0, None).unwrap();
    let mut environment = super::super::super::create_environment();
    environment.add_template("request", source)?;
    environment
        .get_template("request")?
        .render(minijinja::context! {
            typed_reverse_call => families.reverse_lookup(model)
        })
}

#[test]
fn device_pullback_is_the_checked_inlined_body() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let negative = negation(table, 1, 0)?;
        forwarding(table, 2, negative, 10)?;
        Ok(())
    })
    .unwrap();
    let emitted = render(
        table,
        r#"
        {% from "fmi-typed-functions.jinja" import pullbacks %}
        {% set owner = typed_reverse_call(1) %}
        {{ owner.inputs|length }} in {{ owner.outputs|length }} out
        {{ pullbacks([owner], device=true) }}
    "#,
    )
    .unwrap();
    assert!(emitted.contains("2 in 2 out"));
    assert!(emitted.contains("int rumoca_pure_reverse_1("));
    assert!(!emitted.contains("rumoca_pure_reverse_0"));
    assert!(!emitted.contains("rumoca_pure_directional_"));
}

#[test]
fn a_missing_or_nonrepresentative_owner_cannot_be_requested() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        passthrough(table, 1, 0)?;
        passthrough(table, 2, 10)?;
        Ok(())
    })
    .unwrap();
    for id in [1, 2, u32::MAX] {
        let source = format!("{{{{ typed_reverse_call({id}) }}}}");
        let err = render(table.clone(), &source).unwrap_err();
        assert!(err.to_string().contains("no retained typed entry"), "{err}");
    }
}

#[test]
fn an_assertion_is_never_silently_dropped_from_a_pullback() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(901),
            vec![],
            vec![solve::SolvePureCallOutput::assertion_predicate()],
            span(900),
            |builder, _, outputs| {
                let condition = builder.constant(solve::SolveValue::boolean(false), span(901))?;
                let assertion = builder.assertion_output(0, span(902))?;
                builder.check_assertion(assertion, condition, &[], span(903), |_, _, _| Ok(()))?;
                builder.store(outputs[0], condition, span(904))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_eq!(
        render(table, "{{ typed_reverse_call(0) is none }}").unwrap(),
        "true"
    );
}
