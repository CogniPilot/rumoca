//! ME-BATCH-001: a derivative seed must not replace a settled public output.
use super::*;

const SOURCE: &str = include_str!("../../fixtures/fmi-batched-getters/MixedRead.mo");
const DRIVER: &str = include_str!("../../fixtures/fmi-batched-getters/mixed.c");

#[test]
fn mixed_numeric_getters_publish_each_observation_at_the_requested_point() {
    let compiled = rumoca::Compiler::new()
        .model("MixedRead")
        .compile_str(SOURCE, "MixedRead.mo")
        .expect("compile nonlinear output and derivative");
    let work = tempdir().unwrap();
    for (target, headers, key) in [
        ("fmi2", "crates/rumoca/tests/fixtures/fmi2-headers", "guid"),
        (
            "fmi3",
            "crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers",
            "instantiationToken",
        ),
    ] {
        let destination = work.path().join(target);
        rumoca::compile_packaged_target(&compiled, "MixedRead", target, destination.clone())
            .expect("package mixed numeric getter FMU");
        let root = destination.join("MixedRead");
        let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
        let driver = root.join("mixed.c");
        let binary = root.join("mixed");
        let mut code = DRIVER.replace("@TOKEN@", lifecycle::attribute(&xml, key));
        for (name, tag) in [
            ("x", "@X@"),
            ("z", "@Z@"),
            ("d", "@D@"),
            ("time", "@T@"),
            ("der(x)", "@DX@"),
        ] {
            let row = xml
                .lines()
                .find(|row| row.contains(&format!("name={name:?}")))
                .unwrap();
            code = code.replace(tag, lifecycle::attribute(row, "valueReference"));
        }
        fs::write(&driver, code).unwrap();
        let mut command = Command::new("cc");
        if target == "fmi2" {
            command.arg("-DTEST_FMI2");
        }
        checked_output(
            command
                .args([
                    "-std=c11",
                    "-Wall",
                    "-Wextra",
                    "-Werror",
                    "-ffp-contract=off",
                ])
                .arg("-I")
                .arg(root.join("sources"))
                .arg("-I")
                .arg(workspace_root().join(headers))
                .arg(&driver)
                .args(lifecycle::source_units(&root))
                .args(["-lm", "-o"])
                .arg(&binary),
            "compile mixed numeric getter driver",
        );
        checked_output(&mut Command::new(binary), "check nonlinear public outputs");
    }
}
