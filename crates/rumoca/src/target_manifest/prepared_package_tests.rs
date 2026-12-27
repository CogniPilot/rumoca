//! Prepared packages retain their rendered inventory and issue only their own
//! build requests and build bindings.

use super::*;
use crate::Compiler;

pub(super) fn decay() -> CompilationResult {
    Compiler::new()
        .model("Decay")
        .compile_str(
            "model Decay input Real gain = 2; output Real y; equation y = gain * time; end Decay;",
            "Decay.mo",
        )
        .unwrap()
}

#[test]
fn a_prepared_component_package_retains_metadata_and_declares_one_build_slot() {
    let prepared = prepare_packaged_target(&decay(), "Decay", "fmi-ls-wasm").unwrap();
    assert_eq!(prepared.build_slots(), ["component"]);
    let request = prepared.build_request("component").unwrap();
    assert!(
        request
            .files()
            .contains_key(Path::new("modelDescription.xml"))
    );
    let error = prepared.build_request("undeclared").err().unwrap();
    assert!(!error.to_string().is_empty());
}

#[test]
fn a_build_binding_is_accepted_only_by_the_inventory_that_issued_it() {
    let result = decay();
    let prepared = prepare_packaged_target(&result, "Decay", "fmi-ls-wasm").unwrap();
    let foreign = prepare_packaged_target(&result, "Decay", "fmi-ls-wasm").unwrap();
    let binding = prepared.build_request("component").unwrap().binding();
    assert!(prepared.accepts_build(&binding));
    assert!(!foreign.accepts_build(&binding));
    assert_eq!(sealed_slot(&prepared, &binding).unwrap(), "component");
    let error = sealed_slot(&foreign, &binding).unwrap_err();
    assert!(error.to_string().contains("foreign prepared inventory"));
}

#[test]
fn packaging_refuses_raw_templates_and_targets_without_a_package() {
    let result = decay();
    let raw = prepare_packaged_target(&result, "Decay", "model.jinja")
        .err()
        .unwrap();
    assert!(raw.to_string().contains("raw template"));
    let unpackaged = prepare_packaged_target(&result, "Decay", "base-modelica")
        .err()
        .unwrap();
    assert!(
        unpackaged
            .to_string()
            .contains("does not declare a package")
    );
}

#[test]
fn the_direct_wasm_target_publishes_a_continuous_derivative_without_model_sources() {
    let result = Compiler::new()
        .model("Tank")
        .compile_str(
            "model Tank output Real x(start = 1, fixed = true); equation der(x) = -x; end Tank;",
            "Tank.mo",
        )
        .unwrap();
    let prepared = prepare_packaged_target(&result, "Tank", "fmi-ls-wasm").unwrap();
    assert_eq!(prepared.build_slots(), ["component"]);
    let request = prepared.build_request("component").unwrap();
    let files = request.files();
    assert!(
        files
            .keys()
            .all(|path| !path.starts_with("csrc") && !path.starts_with("sources"))
    );
    assert!(!files.contains_key(Path::new("Cargo.toml")));
    let xml = std::str::from_utf8(&files[Path::new("modelDescription.xml")]).unwrap();
    assert!(xml.contains(r#"name="der(x)""#), "{xml}");
    assert!(
        xml.contains(r#"<ContinuousStateDerivative valueReference="#),
        "{xml}"
    );
    assert!(xml.contains("<CoSimulation "));
    assert!(!xml.contains("<ModelExchange"));
    prepare_packaged_target(&result, "Tank", "fmi-ls-wasm-kernel").unwrap();
}

#[test]
fn direct_wasm_keeps_an_implicit_algebraic_constraint_out_of_the_explicit_schedule() {
    let result = Compiler::new().model("Implicit").compile_str(
        "model Implicit Real x(start=1); Real a(start=1); equation der(x)=a; a*a=x; end Implicit;",
        "Implicit.mo",
    ).unwrap();
    let error = prepare_packaged_target(&result, "Implicit", "fmi-ls-wasm")
        .err()
        .expect("projection is not an exact assignment");
    let reason = format!("{error:#}");
    assert!(
        reason.contains("residual_equations")
            || reason.contains("requires projection")
            || reason.contains("exact causal refresh"),
        "{reason}"
    );
}

/// The direct Wasm target has no clock partitions either: a clocked model
/// without a state is refused there by the same gate, and packaged by the
/// general target.
#[test]
fn the_direct_wasm_target_refuses_a_clock_that_the_general_target_packages() {
    let result = Compiler::new()
        .model("Ticks")
        .compile_str(
            "model Ticks parameter Real gain = 2 annotation(Evaluate = false); \
             Clock c = Clock(1, 10); output Real y(start = 0); \
             equation when c then y = gain; end when; end Ticks;",
            "Ticks.mo",
        )
        .unwrap();
    let error = prepare_packaged_target(&result, "Ticks", "fmi-ls-wasm")
        .err()
        .expect("Ticks has a clock");
    assert!(
        format!("{error:#}").contains("unsupported-feature:clocks"),
        "{error:#}"
    );
    prepare_packaged_target(&result, "Ticks", "fmi-ls-wasm-kernel").unwrap();
}

/// A rumoca built without the direct export's feature still prepares its
/// package, but publishing it is refused by name: there is no fixed guest.
#[cfg(all(feature = "component-build", not(feature = "native-fmi-ls-build")))]
#[test]
fn the_direct_export_is_refused_without_its_feature() {
    let output = tempfile::tempdir().unwrap();
    let error = compile_packaged_target(
        &decay(),
        "Decay",
        "fmi-ls-wasm",
        output.path().join("generated"),
    )
    .expect_err("no fixed guest to link to");
    assert!(
        format!("{error:#}").contains(
            "`fmi-ls-wasm` needs a rumoca built with `--features native-fmi-ls-build`; \
             `fmi-ls-wasm-kernel` packages the model without it"
        ),
        "{error:#}"
    );
    assert!(!output.path().join("generated").join("Decay.fmu").exists());
}
