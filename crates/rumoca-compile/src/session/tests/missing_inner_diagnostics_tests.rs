use super::*;

/// A part whose outer has no inner fails on its own (here the synthesized
/// inner's input is unbound). The inner class's authored missingInnerMessage
/// explains that failure, so the compile failure reports it, as the editor
/// diagnostics do, not only when the compile succeeds.
const PART_WITHOUT_SCENARIO: &str = r#"
package P
  model W
    input Real f;
    annotation(missingInnerMessage = "This part needs an inner W: place it in a scenario");
  end W;
  model Part
    outer W world;
    Real y = world.f;
  end Part;
  model Scenario
    inner W world(f = 1);
    Part part;
  end Scenario;
end P;
"#;

const AUTHORED: &str = "This part needs an inner W: place it in a scenario";

/// The editor reports the synthesized inner as its own WI013 warning.
fn authored_missing_inner_warning(diagnostics: &[CommonDiagnostic]) -> bool {
    diagnostics.iter().any(|diagnostic| {
        diagnostic.code.as_deref() == Some("WI013") && diagnostic.message.contains(AUTHORED)
    })
}

/// A compile failure carries it as a WI013 note on the error it explains.
fn authored_missing_inner_note(diagnostics: &[CommonDiagnostic]) -> bool {
    diagnostics.iter().any(|diagnostic| {
        diagnostic.is_error()
            && diagnostic
                .notes
                .iter()
                .any(|note| note.starts_with("WI013") && note.contains(AUTHORED))
    })
}

#[test]
fn a_failing_part_reports_the_authored_missing_inner_message() {
    let mut session = Session::default();
    session
        .add_document("test.mo", PART_WITHOUT_SCENARIO)
        .unwrap();
    let PhaseResult::Failed { diagnostics, .. } = session.compile_model_phases("P.Part").unwrap()
    else {
        panic!("a part without its inner fails on its own");
    };
    assert!(
        authored_missing_inner_note(&diagnostics),
        "the compile failure carries the message: {diagnostics:?}"
    );
    // The strict compile the CLI renders: the unbalanced model has no source
    // label, so its failure is anchored at the model and keeps the note.
    let strict = session
        .compile_model_dae_strict_reachable_uncached_with_recovery_detailed("P.Part")
        .expect_err("a part without its inner fails on its own");
    assert!(
        strict.failures.iter().any(|failure| failure
            .notes
            .iter()
            .any(|note| note.starts_with("WI013") && note.contains(AUTHORED))),
        "the strict failure carries the message: {:?}",
        strict.failures
    );
    let editor = session.compile_model_diagnostics("P.Part");
    assert!(
        authored_missing_inner_warning(&editor.diagnostics),
        "the editor diagnostics carry the message: {editor:?}"
    );
}

#[test]
fn a_part_placed_in_its_scenario_has_no_missing_inner_warning() {
    let mut session = Session::default();
    session
        .add_document("test.mo", PART_WITHOUT_SCENARIO)
        .unwrap();
    assert!(
        matches!(
            session.compile_model_phases("P.Scenario").unwrap(),
            PhaseResult::Success(_)
        ),
        "the scenario compiles"
    );
    let editor = session.compile_model_diagnostics("P.Scenario");
    assert!(
        !editor
            .diagnostics
            .iter()
            .any(|diagnostic| diagnostic.code.as_deref() == Some("WI013")),
        "no synthesized inner: {editor:?}"
    );
}

/// A real Flatten failure (a flow and a non-flow connector connected) in a
/// part whose outer has no inner: the Flat-only strict compile (`--emit
/// flat-json`) and the phase result carry the authored message on that
/// failure, through the same converter as the DAE compile.
const FLATTEN_FAILURE_WITHOUT_SCENARIO: &str = r#"
package P
  model World
    Real field = 1;
    annotation(missingInnerMessage = "Place this part in a scenario with an inner World");
  end World;
  connector FlowPin
    Real v;
    flow Real i;
  end FlowPin;
  connector NonFlowPin
    Real v;
    Real i;
  end NonFlowPin;
  model Part
    outer World world;
    FlowPin a;
    NonFlowPin b;
    Real y = world.field;
  equation
    connect(a, b);
  end Part;
end P;
"#;

#[test]
fn a_flatten_failure_reports_the_authored_missing_inner_message() {
    const MESSAGE: &str = "Place this part in a scenario with an inner World";
    let carries = |notes: &[String]| {
        notes
            .iter()
            .any(|note| note.starts_with("WI013") && note.contains(MESSAGE))
    };
    let mut session = Session::default();
    session
        .add_document("test.mo", FLATTEN_FAILURE_WITHOUT_SCENARIO)
        .unwrap();
    let flat = session
        .compile_model_flat_strict_reachable_uncached_with_recovery_detailed("P.Part")
        .expect_err("the flow mismatch fails in Flatten");
    assert_eq!(
        flat.phase,
        Some(FailedPhase::Flatten),
        "{:?}",
        flat.failures
    );
    assert!(
        flat.failures.iter().any(|failure| carries(&failure.notes)),
        "the Flat-only failure carries the message: {:?}",
        flat.failures
    );
    let PhaseResult::Failed {
        phase, diagnostics, ..
    } = session.compile_model_phases("P.Part").unwrap()
    else {
        panic!("the flow mismatch fails");
    };
    assert_eq!(phase, FailedPhase::Flatten);
    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| carries(&diagnostic.notes)),
        "the phase result carries the message: {diagnostics:?}"
    );
}
