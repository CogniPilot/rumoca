//! The `rust-fixed-ode` event runtime locates state events with the same
//! bracket arithmetic and location plan as every other executor.

use rumoca_ir_solve::fmi::RootLocationPlan;
use rumoca_phase_codegen::{render_flat_template_with_name, templates::builtin_target};

fn runtime_source(file: &str) -> &'static str {
    let source = builtin_target("rust-fixed-ode")
        .and_then(|target| target.template_source(file))
        .expect("rust-fixed-ode bundles its event runtime");
    source
        .strip_prefix("{% raw %}")
        .and_then(|body| body.strip_suffix("{% endraw %}"))
        .expect("a verbatim runtime partial")
}

/// The linked implementation alone has the unit-test module.
#[test]
fn the_event_runtime_carries_the_shared_root_bracket_verbatim() {
    let source = include_str!("../../../rumoca-ir-solve/src/fmi/root_location/bracket.rs");
    let (items, _) = source.split_once("\n#[cfg(test)]").unwrap();
    assert_eq!(runtime_source("bracket.rs"), items);
}

/// Only the owning unit prints the Real helpers. Rendering the partial in
/// isolation must yield exactly the linked helpers and Modelica arithmetic.
#[test]
fn the_location_partial_registers_its_extrema_with_the_rendering_unit() {
    let rendered = render_flat_template_with_name(
        &rumoca_ir_flat::Model::new(),
        r#"{% set body %}{% include "rust-fixed-ode-location-kernels.jinja" %}{% endset %}{{ real_extremum_prelude("rust") }}
{{ body }}"#,
        "Probe",
    )
    .unwrap();
    let (helpers, body) = rendered.split_once("\n\n").unwrap();
    let (header, kernels) = body.split_once("\n\n").unwrap();
    let linked = include_str!("../../../rumoca-ir-solve/src/fmi/root_location/kernels.rs");
    assert_eq!(format!("{header}\n\n{helpers}\n\n{kernels}"), linked);
}

/// The runtime's location constants are the standard plan's.
#[test]
fn the_event_runtime_reads_the_standard_location_plan() {
    let plan = RootLocationPlan::STANDARD;
    let runtime = runtime_source("events.rs");
    assert!(runtime.contains(&format!(
        "const MINMAX_SLACK: u32 = {};",
        plan.minmax_slack()
    )));
    assert!(runtime.contains(&format!(
        "const REFINEMENT_CAP: usize = {};",
        plan.refinement_iteration_cap()
    )));
    assert!(runtime.contains("const LOCATION_EPSILONS: f64 = 100.0;"));
    assert!(runtime.contains(&format!(
        "const SLIDING_STREAK: u32 = {};",
        plan.sliding_streak()
    )));
    assert!(runtime.contains("const SLIDING_GAP: f64 = 1.0e-5 * 1.0e-3;"));
    assert_eq!(plan.sliding_gap(plan.scan_resolution(0.0)), 1.0e-5 * 1.0e-3);
    assert_eq!(plan.interval_roundoff(1.0, 0.0), 100.0 * f64::EPSILON);
}
