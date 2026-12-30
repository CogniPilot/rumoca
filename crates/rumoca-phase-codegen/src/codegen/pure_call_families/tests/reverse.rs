use super::*;
use crate::differentiation::{Costs, Mode, Policy};
use std::sync::Arc;

fn render(table: solve::SolvePureCallTable, source: &str) -> Result<String, minijinja::Error> {
    render_with_policy(table, source, None)
}

fn render_with_policy(
    table: solve::SolvePureCallTable,
    source: &str,
    policy: Option<&Policy>,
) -> Result<String, minijinja::Error> {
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
            typed_pullback_call => families.pullback_lookup(model.clone(), policy).unwrap(),
            typed_device_closure => families.device_closure(model.clone()),
            typed_reverse_call => families.reverse_lookup(model)
        })
}

#[test]
fn device_scalar_arithmetic_does_not_emit_single_trip_loops() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let scalar = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()));
        table.add_owner(
            identity(1),
            vec![scalar.clone()],
            vec![solve::SolvePureCallOutput::result(scalar)],
            span(1),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], span(2))?;
                let negative = builder.unary(solve::SolveUnaryOperator::Negate, value, span(3))?;
                builder.store(outputs[0], negative, span(4))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let emitted = render(
        table,
        r#"
        {% from "fmi-typed-functions.jinja" import pullbacks %}
        {{ pullbacks([typed_reverse_call(0)], device=true) }}
    "#,
    )
    .unwrap();
    assert!(emitted.contains("{ const size_t k=0;"));
    assert!(!emitted.contains("for (size_t k=0; k<1; ++k)"));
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

fn composed() -> solve::SolvePureCallTable {
    solve::SolvePureCallTable::construct(profile(), |table| {
        let negative = negation(table, 1, 0)?;
        forwarding(table, 2, negative, 10)?;
        Ok(())
    })
    .unwrap()
}

#[cfg(target_os = "linux")]
#[test]
fn private_cotangents_preserve_nullable_calls_in_both_modes() {
    for mode in [Mode::Forward, Mode::Reverse] {
        let policy = Policy {
            mode,
            ..Default::default()
        };
        let result = render_with_policy(
            composed(),
            "{{ typed_pullback_call(0,[2]) }}",
            Some(&policy),
        );
        assert!(result.is_err());
        let code = render_with_policy(
            composed(),
            r#"
{% from "fmi-typed-functions.jinja" import function_prototypes, functions, pullbacks %}
{% set table={"owners":typed_device_closure([0],[]), "forwards_assertions":false, "observes_assertions":false} %}
{{ function_prototypes(table,device=true) }}
{{ functions(table,device=true) }}
{{ pullbacks([typed_pullback_call(0,[1])],device=true) }}
int main() {
    double x[]={2,4,-6}, seed[]={8,-16,12}, result[]={0,0,0}, grad[]={0,0,0};
    const void* in[]={x,seed};
    void* out[]={result,grad};
    assert(rumoca_pure_reverse_0<true>(in,out,nullptr)==0);
    for (int i=0; i<3; ++i) {
        assert(result[i]==-x[i]);
        assert(grad[i]==-seed[i]);
    }
    out[0]=nullptr;
    assert(rumoca_pure_reverse_0<true>(in,out,nullptr)==0);
    out[1]=nullptr;
    assert(rumoca_pure_reverse_0<true>(in,out,nullptr)!=0);
    assert(rumoca_pure_reverse_0<false>(in,out,nullptr)==0);
}
"#,
            Some(&policy),
        ).unwrap();
        super::device::run_device_code(&code);
    }
}

#[test]
fn column_sweeps_link_their_own_directional_closure_only_once() {
    let policy = Policy {
        mode: Mode::Forward,
        ..Default::default()
    };
    let code = render_with_policy(composed(), r#"
        {% from "fmi-typed-functions.jinja" import pullbacks %}
        {% set entry = typed_pullback_call(1) %}
        {{ entry.ad_mode }} {{ entry.ad_sweeps }} {{ entry.inputs|length }} in {{ entry.outputs|length }} out
        {{ pullbacks([entry, typed_pullback_call(0)], device=true) }}
    "#, Some(&policy)).unwrap();
    assert!(code.contains("forward 3 2 in 2 out"));
    for id in [0, 1] {
        let name = format!("rumoca_pure_vjp_directional_{id}(");
        assert_eq!(code.matches(&format!("int {name}")).count(), 1, "{code}");
        assert!(code.matches(&name).count() >= 2, "{code}");
        assert!(code.contains(&format!("int rumoca_pure_reverse_{id}(")));
    }
}

#[test]
fn whole_product_times_drive_selection_within_the_workspace_limit() {
    let mut policy = Policy {
        costs: vec![Costs {
            family: 1,
            forward_ns: 7.try_into().unwrap(),
            reverse_ns: 9.try_into().unwrap(),
            forward_bytes: Some(128),
            reverse_bytes: Some(32),
        }],
        ..Default::default()
    };
    let source = "{{ typed_pullback_call(1).ad_mode }} {{ typed_reverse_call(1).ad_mode }}";
    let mode = |p: &Policy| render_with_policy(composed(), source, Some(p));
    assert_eq!(mode(&policy).unwrap(), "forward reverse");
    policy.max_workspace_bytes = Some(32);
    assert_eq!(mode(&policy).unwrap(), "reverse reverse");
    policy.mode = Mode::Forward;
    let err = mode(&policy).unwrap_err();
    assert!(
        err.to_string().contains("no legal Forward pullback"),
        "{err}"
    );
    policy.mode = Mode::Reverse;
    policy.max_workspace_bytes = None;
    assert_eq!(mode(&policy).unwrap(), "reverse reverse");
}

#[test]
fn work_count_prices_the_callee_and_the_number_of_forward_seeds() {
    let mode = "{{ typed_pullback_call(1).ad_mode }}";
    let policy = Policy::default();
    assert_eq!(
        render_with_policy(composed(), mode, Some(&policy)).unwrap(),
        "reverse"
    );
}

#[test]
fn forced_forward_cannot_discard_an_assertion() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(902),
            vec![],
            vec![solve::SolvePureCallOutput::assertion_predicate()],
            span(910),
            |b, _, outputs| {
                let condition = b.constant(solve::SolveValue::boolean(false), span(911))?;
                let assertion = b.assertion_output(0, span(912))?;
                b.check_assertion(assertion, condition, &[], span(913), |_, _, _| Ok(()))?;
                b.store(outputs[0], condition, span(914))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let policy = Policy {
        mode: Mode::Forward,
        ..Default::default()
    };
    let err = render_with_policy(table, "{{ typed_pullback_call(0) }}", Some(&policy)).unwrap_err();
    assert!(
        err.to_string().contains("no legal Forward pullback"),
        "{err}"
    );
}

#[test]
fn a_shared_scalar_direction_prices_less_than_many_reverse_sum_paths() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        let scalar = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()));
        table.add_owner(
            identity(1),
            vec![scalar.clone()],
            vec![solve::SolvePureCallOutput::result(scalar); 4],
            span(1),
            |builder, inputs, outputs| {
                let mut value = builder.load(inputs[0], span(1))?;
                for (i, &out) in outputs.iter().enumerate() {
                    value = builder.binary(
                        solve::SolveBinaryOperator::Multiply,
                        value,
                        value,
                        span(2 * i + 2),
                    )?;
                    builder.store(out, value, span(2 * i + 3))?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let code = render_with_policy(
        table,
        "{{ typed_pullback_call(0).ad_mode }} {{ typed_pullback_call(0).ad_sweeps }}",
        Some(&Policy::default()),
    )
    .unwrap();
    assert_eq!(code, "forward 1");
}
