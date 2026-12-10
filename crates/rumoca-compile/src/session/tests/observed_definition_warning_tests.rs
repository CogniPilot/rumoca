//! WD002 (SPEC_0022 EXPR-012): a discrete-valued definition that is accepted
//! as an unread observation is reported at its source.

use super::*;

const OBSERVED_SOURCE: &str = r#"
package Obs
  model Signal
    type Aspect = enumeration(Red, Green);
    output Aspect lamp;
    output Aspect held;
    Integer count;
  equation
    lamp = noEvent(if time < 1 then Aspect.Red else Aspect.Green);
    held = if time < 1 then Aspect.Red else Aspect.Green;
    count = noEvent(integer(time));
  end Signal;
  model Read
    Integer n = noEvent(if time > 0.5 then 1 else 0);
    Real y = n;
  end Read;
end Obs;
"#;

fn observed_session() -> Session {
    let mut session = Session::default();
    session
        .add_document("Obs.mo", OBSERVED_SOURCE)
        .expect("document should parse");
    session
}

/// Each WD002 as `message @ line`, the line zero-based.
fn observed_warnings(model: &str) -> Vec<String> {
    let diagnostics = observed_session().compile_model_diagnostics(model);
    let source_map = diagnostics
        .source_map
        .expect("diagnostics carry their sources");
    diagnostics
        .diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.code.as_deref() == Some("WD002"))
        .map(|diagnostic| {
            assert_eq!(
                diagnostic.severity,
                rumoca_core::DiagnosticSeverity::Warning
            );
            let label = diagnostic.labels.first().expect("WD002 has a label");
            let location = crate::compile::source_span_location(&source_map, label.span)
                .expect("WD002 points into the source");
            format!("{} @ {}", diagnostic.message, location.start.line)
        })
        .collect()
}

#[test]
fn an_unread_continuous_time_definition_of_a_discrete_valued_variable_warns() {
    let warnings = observed_warnings("Obs.Signal");
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    // `lamp`, whose relation is inside noEvent, at its equation.
    assert!(
        warnings[0].starts_with("`lamp` is discrete-valued") && warnings[0].ends_with("@ 8"),
        "{warnings:?}"
    );
    // `count`: integer() inside noEvent generates no event either.
    assert!(
        warnings[1].starts_with("`count` is discrete-valued") && warnings[1].ends_with("@ 10"),
        "{warnings:?}"
    );
    // `held` is a discrete-time expression: its relation generates the event.
    assert!(
        warnings.iter().all(|warning| !warning.contains("`held`")),
        "{warnings:?}"
    );
}

#[test]
fn a_read_continuous_time_definition_is_refused_without_the_warning() {
    let diagnostics = observed_session().compile_model_diagnostics("Obs.Read");
    let codes: Vec<_> = diagnostics
        .diagnostics
        .iter()
        .filter_map(|diagnostic| diagnostic.code.as_deref())
        .collect();
    assert!(codes.contains(&"ED023"), "{codes:?}");
    assert!(!codes.contains(&"WD002"), "{codes:?}");
}
