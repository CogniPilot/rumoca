//! A pure call whose Boolean input has a proven value is bound in Solve IR and
//! rendered through its own specialized body; a call whose Boolean is an
//! editable parameter or an input keeps the general body. An input is proven
//! in one of two ways (`ScalarBooleanCall::bindings`): it is loaded from a
//! cell the FMI storage proof shows no one can write (a `constant`), or it
//! already reached the call as a literal (a `final` parameter, which is
//! evaluated at translation). This is the render
//! half of `cli_target_fmi::constant_parameters`, which also runs the FMU and
//! is built only with the template-runtime tests.

const SOURCE: &str = include_str!("../fixtures/boolean_calls/BooleanControl.mo");

fn rendered(file: &str) -> String {
    let compiled = rumoca::Compiler::new()
        .model("BooleanControl")
        .compile_str(SOURCE, "BooleanControl.mo")
        .unwrap_or_else(|error| panic!("compile BooleanControl: {error:#}"));
    let files = rumoca::render_target_files(&compiled, "BooleanControl", "fmi3", None).unwrap();
    files
        .iter()
        .find(|unit| unit.path == file)
        .unwrap_or_else(|| panic!("fmi3 renders {file}"))
        .content
        .clone()
}

/// Only the call bound to the constant `fixedOff` takes the specialized body,
/// for value calls (`rmc_assign.c`) and fault-observation calls (`model.c`)
/// alike. `fixedOff` is read from its parameter cell, so the call is bound
/// only because the FMI storage proof holds for that cell: with no proven
/// cell reaching the renderer this row fails.
#[test]
fn only_the_proven_constant_boolean_selects_the_bound_body() {
    for (file, kind) in [
        ("sources/rmc_assign.c", "pure"),
        ("sources/model.c", "observe"),
    ] {
        let code = rendered(file);
        let prefix = format!("int status=rumoca_scalar_{kind}_");
        let calls: Vec<_> = code.lines().filter(|line| line.contains(&prefix)).collect();
        // Of the three call sites only `fixedOff`'s is bound, so wherever a
        // unit renders the calls (model.c renders each site twice), there are
        // two general calls for every bound one.
        let bound = calls.iter().filter(|line| line.contains("_b0_0(")).count();
        assert!(bound > 0, "{file}: the constant call is bound: {calls:#?}");
        assert_eq!(
            calls.len() - bound,
            2 * bound,
            "{file}: the editable and live calls keep the general body: {calls:#?}"
        );
    }
}

/// A `final` Boolean parameter is evaluated at translation, so its value
/// reaches the call as a literal and the call is bound without the storage
/// proof (which admits only constants; a parameter start grants none). This
/// row is the literal arm of the binding: it passes with no proven cell at
/// all and fails when literal inputs are not bound.
#[test]
fn a_final_boolean_parameter_reaches_the_call_as_a_literal_and_binds() {
    let source = format!(
        "{SOURCE}\nmodel FinalFlag\n  extends BooleanControl;\n  final parameter Boolean on = true;\n  \
         output Real finalPressure = pressure(on,speed,{{2,3,4}});\nend FinalFlag;\n"
    );
    let compiled = rumoca::Compiler::new()
        .model("FinalFlag")
        .compile_str(&source, "FinalFlag.mo")
        .unwrap_or_else(|error| panic!("compile FinalFlag: {error:#}"));
    let files = rumoca::render_target_files(&compiled, "FinalFlag", "fmi3", None).unwrap();
    let assign = &files
        .iter()
        .find(|unit| unit.path == "sources/rmc_assign.c")
        .expect("fmi3 renders rmc_assign.c")
        .content;
    assert!(
        assign
            .lines()
            .any(|line| line.contains("int status=rumoca_scalar_pure_") && line.contains("_b0_1(")),
        "the call on the final parameter takes the body bound to true: {assign}"
    );
}
