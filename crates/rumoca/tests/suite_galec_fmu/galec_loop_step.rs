// SPDX-License-Identifier: Apache-2.0
//! MLS §11.2.2, GAL-028/030. A one-iteration loop still updates the
//! generated counter after its last pass. Its step must fit the target.

use super::cc_support::{GALEC_KERNEL_LIBRARY, assurance_c99_cc};
use super::cli_support::{diagnostic_contains, run_compile_target, write_fixture};
use std::fs;
use std::process::Command;

const MODEL: &str = "LoopStep";
const SOURCE: &str = r#"
model LoopStep
  function h
    input Real u;
    output Real r;
  algorithm
    r := 1.0;
    for i in 1:9223372036854775807:2 loop
      r := r + u;
    end for;
  end h;
  constant Real samplePeriod = 0.001;
  input Real x;
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    y = h(x);
  end when;
end LoopStep;
"#;

#[test]
fn a_function_step_outside_the_integer_profile_is_refused_before_rendering() {
    let dir = tempfile::tempdir().unwrap();
    let file = write_fixture(dir.path(), MODEL, SOURCE);
    for target in [
        "embedded-c-galec",
        #[cfg(feature = "fmu-packaging")]
        "galec-production",
    ] {
        let out = dir.path().join(target);
        let result = run_compile_target(&file, target, &out);
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert!(!result.status.success(), "{target} accepted i64::MAX step");
        assert!(
            diagnostic_contains(&stderr, "EL007")
                && diagnostic_contains(&stderr, "unsupported-feature:loop-step"),
            "{target}: {stderr}"
        );
        assert!(!out.join("LoopStep.c").exists());
        assert!(!out.join("LoopStep/ProductionCode/LoopStep.c").exists());
        assert!(!out.join("LoopStep.efmu").exists());
    }
}

#[test]
fn a_descending_function_step_executes_every_iteration() {
    check_range("3:-1:1", "7.0f");
}

#[test]
fn modelica_empty_and_singleton_ranges_keep_their_trip_counts() {
    // Modelica infers +1 even for 3:1. Beta 2 GALEC infers -1 there.
    check_range("3:1", "1.0f");
    check_range("1:-1:3", "1.0f");
    check_range("2:3:2", "3.0f");
}

fn check_range(range: &str, expected: &str) {
    let dir = tempfile::tempdir().unwrap();
    let source = SOURCE.replace("1:9223372036854775807:2", range);
    let file = write_fixture(dir.path(), MODEL, &source);
    let out = dir.path().join("embedded");
    let result = run_compile_target(&file, "embedded-c-galec", &out);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    fs::write(
        out.join("driver.c"),
        r#"#include "LoopStep.h"
int main(void) {
    LoopStepState state = {0};
    state.x = 2.0f;
    LoopStep_startup(&state);
    LoopStep_dostep(&state);
    return ((state.y == EXPECTED) && (state.rumoca_galec_error_signal_status == 0u)) ? 0 : 1;
}
"#
        .replace("EXPECTED", expected),
    )
    .unwrap();
    let executable = out.join("run");
    let compiled = assurance_c99_cc()
        .current_dir(&out)
        .args(["driver.c", "LoopStep.c", GALEC_KERNEL_LIBRARY, "-lm", "-o"])
        .arg(&executable)
        .output()
        .unwrap();
    assert!(
        compiled.status.success(),
        "{}",
        String::from_utf8_lossy(&compiled.stderr)
    );
    assert!(Command::new(executable).status().unwrap().success());
}
