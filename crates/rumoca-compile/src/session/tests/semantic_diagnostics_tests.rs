use super::*;
use crate::session::tests::semantic_cache_tests::{
    expect_cached_child_compile, expect_cold_child_navigation, expect_warm_child_navigation,
    set_child_compile_cache_marker, set_child_diagnostics_cache_sentinel,
};

fn expect_warm_child_diagnostics(session: &mut Session) {
    set_child_diagnostics_cache_sentinel(session);
    let diagnostics = session.compile_model_diagnostics("Child");
    assert!(
        diagnostics
            .diagnostics
            .iter()
            .any(|diag| diag.code.as_deref() == Some("ETEST")),
        "unrelated edits should keep the Child semantic diagnostics cache warm"
    );
}

fn expect_cold_child_diagnostics(session: &mut Session) {
    let diagnostics = session.compile_model_diagnostics("Child");
    assert!(
        diagnostics
            .diagnostics
            .iter()
            .all(|diag| diag.code.as_deref() != Some("ETEST")),
        "rebuilt Child diagnostics should stay clean"
    );
}

#[test]
fn save_semantic_diagnostics_use_dedicated_cache_namespace() {
    let source = r#"model M
  Real x(start=0);
equation
  der(x) = 1;
end M;
"#;

    let mut session = Session::default();
    session
        .add_document("test.mo", source)
        .expect("document should parse");

    let first = session.semantic_diagnostics_query("M", SemanticDiagnosticsMode::Save);
    assert!(
        first.diagnostics.is_empty(),
        "save diagnostics should build cleanly before cache mutation"
    );
    assert!(
        !session.has_resolved_cached(),
        "save diagnostics should not populate the model-stage resolved owner"
    );
    assert_eq!(
        session
            .query_state
            .flat
            .semantic_diagnostics
            .save_resolution_proofs
            .keys()
            .count(),
        1,
        "save diagnostics should retain exactly one reusable target proof"
    );

    model_stage_semantic_diagnostics_artifact_mut(&mut session, "M", SemanticDiagnosticsMode::Save)
        .diagnostics
        .diagnostics
        .push(CommonDiagnostic::warning(
            "ESAVE",
            "save diagnostics cache sentinel",
            PrimaryLabel::new(Span::DUMMY).with_message("save cache sentinel"),
        ));

    let warm_save = session.semantic_diagnostics_query("M", SemanticDiagnosticsMode::Save);
    assert!(
        warm_save
            .diagnostics
            .iter()
            .any(|diag| diag.code.as_deref() == Some("ESAVE")),
        "save diagnostics should reuse the save-mode cache artifact"
    );

    let standard = session.compile_model_diagnostics("M");
    assert!(
        standard
            .diagnostics
            .iter()
            .all(|diag| diag.code.as_deref() != Some("ESAVE")),
        "standard diagnostics should not reuse save-mode cache artifacts"
    );
}

#[test]
fn save_resolution_proof_is_reused_exactly_then_invalidated_by_document_edit() {
    let mut session = Session::default();
    session
        .add_document(
            "test.mo",
            "model M\n  Real x;\nequation\n  x = 1;\nend M;\n",
        )
        .expect("document should parse");

    let diagnostics = session.semantic_diagnostics_query("M", SemanticDiagnosticsMode::Save);
    assert!(diagnostics.diagnostics.is_empty());
    assert_eq!(
        session
            .query_state
            .flat
            .semantic_diagnostics
            .save_resolution_proofs
            .keys()
            .count(),
        1
    );
    let key = SemanticDiagnosticsCacheKey::new("M", SemanticDiagnosticsMode::Save);
    let saved = session
        .query_state
        .flat
        .semantic_diagnostics
        .save_resolution_proofs
        .get(&key)
        .expect("Save target proof should be cached")
        .resolved
        .clone();
    let reused = session
        .resolve_strict_target("M")
        .unwrap_or_else(|_| panic!("strict target resolution should reuse the Save proof"));
    assert!(
        std::sync::Arc::ptr_eq(&saved, &reused.resolved),
        "strict target resolution must reuse the exact completed proof"
    );

    assert!(
        session
            .update_document(
                "test.mo",
                "model M\n  Real y;\nequation\n  y = 2;\nend M;\n",
            )
            .is_none()
    );
    assert!(
        session
            .query_state
            .flat
            .semantic_diagnostics
            .save_resolution_proofs
            .is_empty(),
        "document edits must invalidate the completed Save resolution proof"
    );
}

#[test]
fn strict_dae_compile_retains_its_resolution_for_save_diagnostics() {
    let mut session = Session::default();
    session
        .add_document(
            "test.mo",
            "model M\n  Real x(start = 0);\nequation\n  der(x) = 1;\nend M;\n",
        )
        .expect("document should parse");

    session
        .compile_model_dae_strict_reachable_uncached_with_recovery("M")
        .expect("M compiles");
    let key = SemanticDiagnosticsCacheKey::new("M", SemanticDiagnosticsMode::Save);
    let retained = session
        .query_state
        .flat
        .semantic_diagnostics
        .save_resolution_proofs
        .get(&key)
        .expect("the strict DAE compile should retain its target resolution")
        .resolved
        .clone();

    let diagnostics = session.semantic_diagnostics_query("M", SemanticDiagnosticsMode::Save);
    assert!(diagnostics.diagnostics.is_empty());
    let read = session
        .query_state
        .flat
        .semantic_diagnostics
        .save_resolution_proofs
        .get(&key)
        .expect("Save diagnostics keep the proof")
        .resolved
        .clone();
    assert!(
        std::sync::Arc::ptr_eq(&retained, &read),
        "Save diagnostics must read the resolution the strict compile retained, not resolve again"
    );
}

#[test]
fn standalone_function_dimensions_can_depend_on_the_arguments() {
    let mut session = Session::default();
    session
        .add_document(
            "Solve.mo",
            r#"
        function Solve
          input Real A[:, size(A, 1)];
          input Real b[size(A, 1)];
          output Real x[size(A, 1)];
        protected
          Integer n = size(A, 1);
          Real scratch[n];
        algorithm
          scratch := b;
          x := scratch;
        end Solve;
        "#,
        )
        .unwrap();
    let result = session.compile_model_diagnostics("Solve");
    assert!(
        result
            .diagnostics
            .iter()
            .all(|d| d.code.as_deref() != Some("ET004")),
        "{:?}",
        result.diagnostics
    );
}

#[test]
fn body_semantic_diagnostics_use_distinct_cache_from_model_stage() {
    let source = r#"function F
  input Real x;
  output Real y;
algorithm
  y := x;
end F;
"#;

    let mut session = Session::default();
    session
        .add_document("test.mo", source)
        .expect("document should parse");

    let first = session.compile_model_diagnostics("F");
    assert!(
        first.diagnostics.is_empty(),
        "function diagnostics should be clean before cache mutation"
    );
    body_semantic_diagnostics_artifact_mut(&mut session, "F", SemanticDiagnosticsMode::Standard)
        .diagnostics
        .diagnostics
        .push(CommonDiagnostic::warning(
            "EBODY",
            "body diagnostics cache sentinel",
            PrimaryLabel::new(Span::DUMMY).with_message("body cache sentinel"),
        ));

    let warm = session.compile_model_diagnostics("F");
    assert!(
        warm.diagnostics
            .iter()
            .any(|diag| diag.code.as_deref() == Some("EBODY")),
        "non-simulatable classes should reuse body-stage diagnostics"
    );
    assert!(
        session
            .query_state
            .flat
            .semantic_diagnostics
            .model_stage_artifacts
            .is_empty(),
        "body-stage diagnostics should not populate the model-stage cache"
    );
}

#[test]
fn simulatable_semantic_diagnostics_merge_body_and_model_stage_layers() {
    let source = r#"model M
  Real x(start=0);
equation
  der(x) = 1;
end M;
"#;

    let mut session = Session::default();
    session
        .add_document("test.mo", source)
        .expect("document should parse");

    let first = session.compile_model_diagnostics("M");
    assert!(
        first.diagnostics.is_empty(),
        "model diagnostics should be clean before cache mutation"
    );
    body_semantic_diagnostics_artifact_mut(&mut session, "M", SemanticDiagnosticsMode::Standard)
        .diagnostics
        .diagnostics
        .push(CommonDiagnostic::warning(
            "EBODY",
            "body diagnostics cache sentinel",
            PrimaryLabel::new(Span::DUMMY).with_message("body cache sentinel"),
        ));
    model_stage_semantic_diagnostics_artifact_mut(
        &mut session,
        "M",
        SemanticDiagnosticsMode::Standard,
    )
    .diagnostics
    .diagnostics
    .push(CommonDiagnostic::warning(
        "EMODEL",
        "model-stage diagnostics cache sentinel",
        PrimaryLabel::new(Span::DUMMY).with_message("model cache sentinel"),
    ));

    let warm = session.compile_model_diagnostics("M");
    assert!(
        warm.diagnostics
            .iter()
            .any(|diag| diag.code.as_deref() == Some("EBODY")),
        "simulatable diagnostics should retain body-stage warnings"
    );
    assert!(
        warm.diagnostics
            .iter()
            .any(|diag| diag.code.as_deref() == Some("EMODEL")),
        "simulatable diagnostics should still include model-stage diagnostics"
    );
}

#[test]
fn interface_semantic_diagnostics_control_model_stage_execution() {
    let source = r#"model M
  Real x(start=0);
equation
  der(x) = 1;
end M;
"#;

    let mut session = Session::default();
    session
        .add_document("test.mo", source)
        .expect("document should parse");

    let first = session.compile_model_diagnostics("M");
    assert!(
        first.diagnostics.is_empty(),
        "model diagnostics should be clean before cache mutation"
    );
    interface_semantic_diagnostics_artifact_mut(
        &mut session,
        "M",
        SemanticDiagnosticsMode::Standard,
    )
    .class_type = Some(rumoca_core::ClassType::Function);
    model_stage_semantic_diagnostics_artifact_mut(
        &mut session,
        "M",
        SemanticDiagnosticsMode::Standard,
    )
    .diagnostics
    .diagnostics
    .push(CommonDiagnostic::warning(
        "EMODEL",
        "model-stage diagnostics cache sentinel",
        PrimaryLabel::new(Span::DUMMY).with_message("model cache sentinel"),
    ));

    let warm = session.compile_model_diagnostics("M");
    assert!(
        warm.diagnostics
            .iter()
            .all(|diag| diag.code.as_deref() != Some("EMODEL")),
        "interface-stage class type should gate model-stage diagnostics on warm reuse"
    );
}

#[test]
fn cache_soak_mixed_edits_keep_unrelated_hits_and_rebuild_on_dependency_changes() {
    let base_v1 = r#"model Base
  Real y(start=0);
equation
  der(y) = 1;
end Base;
"#;
    let base_v2 = r#"model Base
  Real y(start=0);
equation
  der(y) = 3;
end Base;
"#;
    let child = r#"model Child
  Base base;
  Real x(start=0);
equation
  der(x) = base.y;
end Child;
"#;

    let mut session = Session::default();
    session
        .add_document("base.mo", base_v1)
        .expect("Base should parse");
    session
        .add_document("child.mo", child)
        .expect("Child should parse");
    session
        .add_document(
            "noise.mo",
            "model Noise\n  Real z;\nequation\n  z = 0;\nend Noise;\n",
        )
        .expect("Noise should parse");

    assert!(
        matches!(
            session
                .compile_model_phases("Child")
                .expect("Child should compile"),
            PhaseResult::Success(_)
        ),
        "initial Child compile should succeed"
    );
    expect_cold_child_navigation(&mut session);
    expect_cold_child_diagnostics(&mut session);

    for round in 0..8 {
        let marker = format!("cached-child-{round}");
        set_child_compile_cache_marker(&mut session, marker.clone());
        let noise = format!(
            "model Noise\n  Real z;\nequation\n  z = {};\nend Noise;\n",
            round + 1
        );

        let parse_err = session.update_document("noise.mo", &noise);
        assert!(parse_err.is_none(), "Noise edit should remain valid");
        expect_cached_child_compile(&mut session, &marker);
        expect_warm_child_navigation(&mut session);
        expect_warm_child_diagnostics(&mut session);

        let next_base = if round % 2 == 0 { base_v2 } else { base_v1 };
        let parse_err = session.update_document("base.mo", next_base);
        assert!(parse_err.is_none(), "Base edit should remain valid");
        assert!(
            matches!(
                session
                    .compile_model_phases("Child")
                    .expect("dependency edit should invalidate Child compile cache"),
                PhaseResult::Success(_)
            ),
            "dependency edits must rebuild Child compile results"
        );
        expect_cold_child_navigation(&mut session);
        expect_cold_child_diagnostics(&mut session);
    }
}

/// A synthesized inner (WI013, a body warning) and a structurally fixed branch
/// (WD001, a model-stage warning) in one strict-compilable model.
const COMPILED_WARNINGS_SOURCE: &str = r#"package P
  model Env
    parameter Real g = 9.81;
  end Env;
  model M
    outer Env env;
    parameter Boolean b = true;
    Real x(start = 0);
    Real y;
  equation
    y = env.g;
    if b then
      der(x) = 1;
    else
      x = 0;
    end if;
  end M;
end P;
"#;

fn compiled_warnings_session() -> Session {
    let mut session = Session::default();
    session
        .add_document("test.mo", COMPILED_WARNINGS_SOURCE)
        .expect("document should parse");
    session
}

#[test]
fn save_diagnostics_after_a_strict_compile_equal_a_fresh_save_query() {
    let mut compiled = compiled_warnings_session();
    compiled
        .compile_model_dae_strict_reachable_uncached_with_recovery("P.M")
        .expect("P.M compiles");
    let after_compile = compiled.semantic_diagnostics_query("P.M", SemanticDiagnosticsMode::Save);

    let direct = compiled_warnings_session()
        .semantic_diagnostics_query("P.M", SemanticDiagnosticsMode::Save);
    let codes: Vec<_> = direct
        .diagnostics
        .iter()
        .filter_map(|diagnostic| diagnostic.code.as_deref())
        .collect();
    assert!(
        codes.contains(&"WI013") && codes.contains(&"WD001"),
        "the fixture must exercise both a body and a model-stage warning: {codes:?}"
    );
    assert_eq!(
        format!("{:?}", after_compile.diagnostics),
        format!("{:?}", direct.diagnostics),
        "Save diagnostics read from a strict compile must equal those a fresh Save query builds"
    );
    assert_eq!(
        after_compile.global_resolution_failure,
        direct.global_resolution_failure
    );
}

#[test]
fn save_diagnostics_after_a_strict_compile_build_neither_body_nor_model_stage() {
    let mut session = compiled_warnings_session();
    session
        .compile_model_dae_strict_reachable_uncached_with_recovery("P.M")
        .expect("P.M compiles");
    let diagnostics = session.semantic_diagnostics_query("P.M", SemanticDiagnosticsMode::Save);
    assert!(!diagnostics.diagnostics.is_empty());
    let state = &session.query_state.flat.semantic_diagnostics;
    assert!(
        state.body_artifacts.is_empty() && state.model_stage_artifacts.is_empty(),
        "the compile's warnings must answer Save without instantiating, flattening or building the DAE again"
    );
}

#[test]
fn one_shot_export_keeps_the_checked_input_and_reports_warnings_without_phase_caches() {
    let mut session = compiled_warnings_session();
    let compiled = session
        .compile_model_strict_once("P.M")
        .expect("P.M compiles");
    let proof = session.cached_save_resolution_proof("P.M").unwrap();
    assert!(std::ptr::eq(
        proof.resolved.inner(),
        compiled.resolved().inner()
    ));
    let after_compile = session.semantic_diagnostics_query("P.M", SemanticDiagnosticsMode::Save);
    let direct = compiled_warnings_session()
        .semantic_diagnostics_query("P.M", SemanticDiagnosticsMode::Save);
    assert_eq!(
        serde_json::to_value(&after_compile).unwrap(),
        serde_json::to_value(&direct).unwrap(),
    );
    assert!(session.query_state.flat.flat_models.artifacts.is_empty());
    assert!(session.query_state.dae.dae_models.is_empty());
    let diagnostics = &session.query_state.flat.semantic_diagnostics;
    assert!(diagnostics.body_artifacts.is_empty() && diagnostics.model_stage_artifacts.is_empty());
}

#[test]
fn a_document_edit_drops_the_strict_compile_warnings() {
    let mut session = compiled_warnings_session();
    session
        .compile_model_dae_strict_reachable_uncached_with_recovery("P.M")
        .expect("P.M compiles");
    assert_eq!(
        session
            .query_state
            .flat
            .semantic_diagnostics
            .save_compile_warnings
            .keys()
            .count(),
        1
    );
    let _ = session.update_document(
        "test.mo",
        COMPILED_WARNINGS_SOURCE.replace("9.81", "9.8").as_str(),
    );
    assert!(
        session
            .query_state
            .flat
            .semantic_diagnostics
            .save_compile_warnings
            .is_empty(),
        "a document edit must drop the compile's warnings with its resolution proof"
    );
    let rebuilt = session.semantic_diagnostics_query("P.M", SemanticDiagnosticsMode::Save);
    assert!(
        !session
            .query_state
            .flat
            .semantic_diagnostics
            .model_stage_artifacts
            .is_empty(),
        "after an edit Save diagnostics are built again: {:?}",
        rebuilt.diagnostics
    );
}

#[test]
fn unit_warning_keeps_its_place_and_span_on_fresh_cached_and_retained_checks() {
    let source = COMPILED_WARNINGS_SOURCE.replace("Real y;", r#"Real y(unit="bad volts");"#);
    for mode in [
        SemanticDiagnosticsMode::Standard,
        SemanticDiagnosticsMode::Save,
    ] {
        for precompile in [false, true] {
            let mut session = Session::new(SessionConfig {
                unit_metadata_policy: UnitMetadataPolicy::Warn,
                ..SessionConfig::default()
            });
            session.add_document("test.mo", &source).unwrap();
            if precompile {
                session
                    .compile_model_dae_strict_reachable_uncached_with_recovery("P.M")
                    .unwrap();
                session.clear_policy_warnings("P.M");
            }
            for _ in 0..2 {
                let result = session.semantic_diagnostics_query("P.M", mode);
                assert!(!result.global_resolution_failure);
                let codes = result
                    .diagnostics
                    .iter()
                    .map(|d| d.code.as_deref().unwrap())
                    .collect::<Vec<_>>();
                assert_eq!(codes, ["WI013", "ET010", "WD001"]);
                let unit = &result.diagnostics[1];
                assert_eq!(unit.severity, rumoca_core::DiagnosticSeverity::Warning);
                let span = unit.labels[0].span;
                assert_eq!(
                    span.source,
                    rumoca_core::SourceId::from_source_name("test.mo")
                );
                assert_eq!(&source[span.start.0..span.end.0], r#""bad volts""#);
            }
            assert!(
                session
                    .update_document("test.mo", &source.replace("bad volts", "V"))
                    .is_none()
            );
            let clean = session.semantic_diagnostics_query("P.M", mode);
            assert!(
                clean
                    .diagnostics
                    .iter()
                    .all(|d| d.code.as_deref() != Some("ET010"))
            );
        }
    }
}

#[test]
fn failed_typecheck_keeps_its_original_warning_and_error_stream() {
    for policy in [UnitMetadataPolicy::Strict, UnitMetadataPolicy::Warn] {
        let mut session = Session::new(SessionConfig {
            unit_metadata_policy: policy,
            ..SessionConfig::default()
        });
        session
            .add_document("M.mo", r#"model M Real x(unit="bad volts")=true; end M;"#)
            .unwrap();
        for mode in [
            SemanticDiagnosticsMode::Standard,
            SemanticDiagnosticsMode::Save,
        ] {
            let result = session.semantic_diagnostics_query("M", mode);
            assert!(!result.global_resolution_failure);
            let severity = match policy {
                UnitMetadataPolicy::Strict => rumoca_core::DiagnosticSeverity::Error,
                UnitMetadataPolicy::Warn => rumoca_core::DiagnosticSeverity::Warning,
            };
            let diagnostics = result
                .diagnostics
                .iter()
                .map(|d| (d.code.as_deref(), d.severity))
                .collect::<Vec<_>>();
            assert_eq!(
                diagnostics,
                [
                    (Some("ET010"), severity),
                    (Some("ET002"), rumoca_core::DiagnosticSeverity::Error)
                ]
            );
        }
    }
}
