//! Every compile entry point admits its root through `requested_root`: a
//! refused kind fails with `ER100` at the class name, also through the session
//! timing check and a compiled source root, which the CLI does not reach.

use super::*;

const SOURCE: &str = "package PD
  function F
    input Real u;
    output Real y;
  algorithm
    y := u;
  end F;
  model M
    Real x = F(1);
  end M;
end PD;
";

fn session() -> Session {
    let mut session = Session::default();
    session
        .add_document("PD.mo", SOURCE)
        .expect("the source parses");
    session
}

#[test]
fn a_unique_short_name_keeps_its_qualified_result_across_compile_modes() {
    let mut session = session();
    for cached in [false, true] {
        if cached {
            session.build_resolved().expect("PD resolves");
        }
        let report = session.compile_model_strict_reachable_with_recovery("M");
        assert!(report.requested_succeeded(), "{report:?}");
        assert_eq!(report.requested_model, "PD.M");
        let report = session.compile_model_strict_reachable_uncached_with_recovery("M");
        assert!(report.requested_succeeded(), "{report:?}");
        assert!(session.compile_model_strict_once("M").is_ok());
        assert!(
            session
                .compile_model_dae_strict_reachable_uncached_with_recovery("M")
                .is_ok()
        );
        assert!(
            session
                .compile_model_flat_strict_reachable_uncached_with_recovery("M")
                .is_ok()
        );
    }
}

#[test]
fn a_cached_short_name_stops_resolving_when_a_second_package_adds_the_model() {
    let mut session = session();
    assert!(session.compile_model_strict_once("M").is_ok());
    session
        .add_document(
            "Other.mo",
            "package Other model M Real x=2; end M; end Other;",
        )
        .expect("the second source parses");
    assert!(session.compile_model_strict_once("M").is_err());
    for name in ["PD.M", "Other.M"] {
        let report = session.compile_model_strict_reachable_with_recovery(name);
        assert!(report.requested_succeeded(), "{report:?}");
        assert_eq!(report.requested_model, name);
    }
}

fn assert_refusal(context: &str, failures: &[ModelFailureDiagnostic]) {
    let failure = failures
        .first()
        .unwrap_or_else(|| panic!("{context}: the refusal is recorded"));
    assert_eq!(failure.error_code.as_deref(), Some("ER100"), "{context}");
    assert!(
        failure.error.contains("PD.F is a function"),
        "{context}: {}",
        failure.error
    );
    assert!(
        failure.primary_label().is_some(),
        "{context}: labelled at the class name"
    );
}

#[test]
fn the_session_timing_check_refuses_a_function_root() {
    let error = session()
        .check_model_strict_requested_only_with_timing("PD.F")
        .expect_err("a function is no compiled model");
    assert!(error.contains("PD.F is a function"), "{error}");
}

#[test]
fn a_compiled_source_root_refuses_a_function_root() {
    let definition = rumoca_phase_parse::parse_to_ast(SOURCE, "PD.mo").expect("parse");
    let mut source_map = rumoca_core::SourceMap::new();
    source_map.add("PD.mo", SOURCE);
    let source_root = CompiledSourceRoot::from_stored_definition(definition, source_map)
        .expect("the source root builds");
    let report = source_root.compile_model_strict_reachable_uncached_with_recovery("PD.F");
    assert_refusal("uncached report", &report.failures);
    let failure = source_root
        .compile_model_dae_strict_reachable_uncached_with_recovery("PD.F")
        .expect_err("a function is no compiled model");
    assert!(failure.contains("PD.F is a function"), "{failure}");
}

#[test]
fn the_session_strict_report_refuses_a_function_root() {
    let report = session().compile_model_strict_reachable_with_recovery("PD.F");
    assert_refusal("strict report", &report.failures);
}

/// The model listing (bulk compiles, model pickers, the MSL target lists) holds
/// only models, blocks and classes: a record compiles when requested but is not
/// listed, so no edit can move records into bulk targets unnoticed.
#[test]
fn the_model_listing_holds_models_only() {
    let source = "package L
  model M
    Real x = 1;
  end M;
  record R
    Real y = 2;
  end R;
  connector C
    Real e;
    flow Real f;
  end C;
end L;
";
    let definition = rumoca_phase_parse::parse_to_ast(source, "L.mo").expect("parse");
    assert_eq!(
        crate::merge::collect_model_names(&definition),
        vec!["L.M".to_string()]
    );
}
