//! Rust-side unit tests for the pure compile/diagnostics helpers. The full
//! typed-surface behaviour (Model, Result, views) is covered by the Python
//! contract tests in `tests/api_test.py`.

use super::*;
use rumoca_compile::SessionConfig;
use rumoca_compile::codegen::targets::RenderedTargetFile;

// Keep this dispatch-parity fixture inside the currently checked GALEC
// projection. Coupled discrete Real equations have their own fail-closed
// EGT017 coverage in the GALEC phase and CLI suites.
const FIXED_WING_OUTER_LOOP_SOURCE: &str = r#"
model FixedWingOuterLoop
  constant Real samplePeriod = 0.02;
  discrete Real course(start = 0.0);
algorithm
  when sample(0.0, samplePeriod) then
    course := pre(course) + 0.5;
  end when;
end FixedWingOuterLoop;
"#;

#[test]
fn version_is_non_empty() {
    assert!(!version().is_empty());
}

#[test]
fn diagnostics_report_syntax_error() {
    // Missing `;` after `Real x` is a syntax error.
    let diags = diagnostics_for_source("model M Real x end M;", "input.mo");
    assert!(
        diags.iter().any(|d| d.level == "error"),
        "expected an error diagnostic, got {diags:?}"
    );
}

#[test]
fn diagnostics_clean_source_has_no_syntax_error() {
    let diags = diagnostics_for_source("model M Real x; end M;", "input.mo");
    assert!(
        diags
            .iter()
            .all(|d| d.rule.as_deref() != Some("syntax-error")),
        "valid source should not report a syntax error, got {diags:?}"
    );
}

#[test]
fn builtin_targets_exclude_removed_dae_symbolic_schema() {
    let ids: Vec<String> = targets::list_targets().into_iter().map(|t| t.id).collect();
    for removed in [
        "casadi-mx",
        "casadi-sx",
        "jax",
        "julia-mtk",
        "onnx",
        "symforce",
        "sympy",
    ] {
        assert!(!ids.iter().any(|id| id == removed), "{removed}: {ids:?}");
    }
    assert!(ids.iter().any(|id| id == "casadi-ode"));
    assert!(ids.iter().any(|id| id == "jax-ode"));
}

#[test]
fn solver_listing_has_known_families() {
    let solvers = targets::list_solvers();
    assert!(
        solvers
            .iter()
            .any(|s| s.id == "rk-like" && s.family == "explicit")
    );
    assert!(
        solvers
            .iter()
            .any(|s| s.id == "bdf" && s.family == "implicit")
    );
}

/// The listing advertises what a caller can actually select. The SDIRK tableaus
/// were reachable only through the general/implicit DAE construction SPEC 0038
/// removed, so listing them would offer a choice no run can honor.
#[test]
fn solver_listing_omits_solvers_that_cannot_run() {
    let ids: Vec<String> = targets::list_solvers()
        .into_iter()
        .map(|solver| solver.id)
        .collect();
    for removed in ["esdirk34", "trbdf2"] {
        assert!(!ids.iter().any(|id| id == removed), "{removed}: {ids:?}");
    }
    // Every advertised solver resolves through the one authority on names.
    for id in &ids {
        assert!(
            rumoca_core::canonical_solver_name(id).is_ok(),
            "listed solver '{id}' is not a name this tree runs"
        );
    }
}

fn compile_fixed_wing_outer_loop() -> HighLevelCompilationResult {
    let mut session = CompileSession::new(SessionConfig::default());
    let (result, model_name) = compile_source_in_session(
        &mut session,
        FIXED_WING_OUTER_LOOP_SOURCE,
        Some("FixedWingOuterLoop"),
        Source::Inline("FixedWingOuterLoop.mo"),
        &[],
    )
    .expect("FixedWingOuterLoop fixture should compile through the Python binding session path");
    assert_eq!(model_name, "FixedWingOuterLoop");
    result
}

fn rendered_pairs(files: Vec<RenderedTargetFile>) -> Vec<(String, String)> {
    files
        .into_iter()
        .map(|file| (file.path, normalize_dynamic_manifest_content(&file.content)))
        .collect()
}

fn normalize_dynamic_manifest_content(content: &str) -> String {
    let without_uuids = replace_braced_uuids(content);
    let without_time =
        replace_xml_attr_value(&without_uuids, "generationDateAndTime", "{GENERATION_TIME}");
    replace_xml_attr_value(&without_time, "checksum", "{SHA1}")
}

fn replace_xml_attr_value(content: &str, attr: &str, replacement: &str) -> String {
    let needle = format!("{attr}=\"");
    let mut out = String::with_capacity(content.len());
    let mut rest = content;
    while let Some(start) = rest.find(&needle) {
        let value_start = start + needle.len();
        out.push_str(&rest[..value_start]);
        out.push_str(replacement);
        let Some(value_end) = rest[value_start..].find('"') else {
            out.push_str(&rest[value_start..]);
            return out;
        };
        rest = &rest[value_start + value_end..];
    }
    out.push_str(rest);
    out
}

fn replace_braced_uuids(content: &str) -> String {
    let mut out = String::with_capacity(content.len());
    let mut rest = content;
    while let Some(start) = rest.find('{') {
        out.push_str(&rest[..start]);
        let Some(end) = rest[start + 1..].find('}') else {
            out.push_str(&rest[start..]);
            return out;
        };
        let candidate = &rest[start + 1..start + 1 + end];
        if is_uuid_body(candidate) {
            out.push_str("{UUID}");
        } else {
            out.push('{');
            out.push_str(candidate);
            out.push('}');
        }
        rest = &rest[start + end + 2..];
    }
    out.push_str(rest);
    out
}

fn is_uuid_body(value: &str) -> bool {
    value.len() == 36
        && value.chars().all(|ch| ch == '-' || ch.is_ascii_hexdigit())
        && value.chars().filter(|&ch| ch == '-').count() == 4
}

fn assert_binding_codegen_matches_cli_dispatch(target: &str) {
    let result = compile_fixed_wing_outer_loop();
    let binding_files = render_target_files(&result, "FixedWingOuterLoop", target)
        .unwrap_or_else(|err| panic!("binding render for {target} failed: {}", err.0));
    let cli_dispatch_files =
        ::rumoca::render_target_files(&result, "FixedWingOuterLoop", target, None)
            .unwrap_or_else(|err| panic!("CLI dispatch render for {target} failed: {err:#}"));
    assert_eq!(
        rendered_pairs(binding_files),
        rendered_pairs(cli_dispatch_files),
        "Python binding codegen must use the same target dispatcher as rumoca compile"
    );
}

#[test]
fn fixed_wing_outer_loop_embedded_c_galec_matches_cli_dispatch() {
    assert_binding_codegen_matches_cli_dispatch("embedded-c-galec");
}

#[test]
fn fixed_wing_outer_loop_galec_production_matches_cli_dispatch() {
    assert_binding_codegen_matches_cli_dispatch("galec-production");
}

#[test]
fn scalar_names_address_each_array_element_with_its_variable_tag() {
    let source = "model Gains
  parameter Integer n = 2;
  parameter Real w[3] = {1, 2, 3};
  input Real u[2];
  Real x[n](each start = 0, each fixed = true);
equation
  der(x) = fill(w[1] + w[2] + w[3] + u[1] + u[2], n);
end Gains;";
    let mut session = CompileSession::new(SessionConfig::default());
    let (result, _) = compile_source_in_session(
        &mut session,
        source,
        Some("Gains"),
        Source::Inline("Gains.mo"),
        &[],
    )
    .expect("Gains should compile");
    let role = rumoca_compile::compile::VariableRole::Input;
    let inputs: Vec<String> = model::scalar_names_with_role(&result.dae, role, |_| ())
        .into_iter()
        .map(|(name, ())| name)
        .collect();
    assert_eq!(inputs, ["u[1]", "u[2]"]);
    let role = rumoca_compile::compile::VariableRole::Parameter;
    let tunable =
        model::scalar_names_with_role(&result.dae, role, |variable| variable.is_tunable());
    for element in ["w[1]", "w[2]", "w[3]"] {
        assert!(
            tunable.contains(&(element.to_string(), true)),
            "{tunable:?}"
        );
    }
    assert!(!tunable.iter().any(|(name, _)| name == "w"), "{tunable:?}");
}

#[test]
fn an_array_base_name_is_answered_with_how_to_address_its_elements() {
    let scalars = ["w[1]".to_string(), "w[2]".to_string(), "mass".to_string()];
    let message = unknown_scalar_message("parameter", "w", &scalars);
    assert!(message.contains("is an array parameter"), "{message}");
    assert!(message.contains("w[1]"), "{message}");
    assert_eq!(
        unknown_scalar_message("parameter", "mas", &scalars),
        unknown_name_message("parameter", "mas", &scalars)
    );
}

#[test]
fn callable_inputs_sample_on_the_requested_or_default_output_interval() {
    let opts = |dt, t_end| rumoca_sim::SimOptions {
        dt,
        t_end,
        ..rumoca_sim::SimOptions::default()
    };
    assert_eq!(model::output_interval(&opts(Some(0.25), 10.0)), 0.25);
    assert_eq!(model::output_interval(&opts(None, 10.0)), 0.02);
    assert_eq!(model::output_interval(&opts(Some(0.0), 10.0)), 0.02);
    // A very short horizon keeps a floor so sampling stays bounded.
    assert_eq!(model::output_interval(&opts(None, 0.1)), 1.0e-3);
}
