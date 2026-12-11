//! MLS §3.7.2 and §8.5: at the instant a ratio reaches an integer,
//! `integer(v)` and `div(v, 1)` take the exact value of their step there:
//! floor or trunc of the exact ratio. A Co-Simulation output
//! point that lands exactly on that instant reports it.
//!
//! FMI 3.0.1 leaves the limit open for an event that lands exactly on a
//! communication point (§4.1.2, §4.4); Modelica's event semantics decide it.
//!
//! Each case steps the fmi3 Co-Simulation component every 0.05 s and compares
//! the output with the step applied to the ratio at the exact time the
//! component reports.

use super::*;

struct Case {
    model: &'static str,
    source: &'static str,
    /// The exact value at `t`: the step of the model's ratio, on the same
    /// doubles the model computes.
    expected: fn(f64) -> i64,
}

const RISING: Case = Case {
    model: "RisingFloor",
    source: "
model RisingFloor
  Real x(start = 0, fixed = true);
  Integer k;
equation
  der(x) = 1;
  k = integer(10 * time + 0.5);
end RisingFloor;",
    expected: |t| (10.0 * t + 0.5).floor() as i64,
};

/// A falling ratio meets each integer from above: at the instant it is
/// exactly n, floor gives n, which is the value before the switch in time.
const FALLING: Case = Case {
    model: "FallingFloor",
    source: "
model FallingFloor
  Real x(start = 0, fixed = true);
  Integer k;
equation
  der(x) = 1;
  k = integer(10.5 - 10 * time);
end FallingFloor;",
    expected: |t| (10.5 - 10.0 * t).floor() as i64,
};

/// `div` truncates: below zero the exact value at an integer is the one
/// before a rising switch, and there is no switch at zero itself.
const TRUNCATED: Case = Case {
    model: "TruncatedQuotient",
    source: "
model TruncatedQuotient
  Real x(start = 0, fixed = true);
  Real q;
equation
  der(x) = 1;
  q = div(10 * time - 4.5, 1.0);
end TruncatedQuotient;",
    expected: |t| (10.0 * t - 4.5).trunc() as i64,
};

/// The value of `name` after each 0.05 s `fmi3DoStep` of the packaged C
/// component, with the step end the component reached.
fn component_trace(case: &Case, name: &str, getter: &str, c_type: &str) -> Vec<(f64, f64)> {
    let work = tempdir().unwrap();
    let compiled = rumoca::Compiler::new()
        .model(case.model)
        .compile_str(case.source, &format!("{}.mo", case.model))
        .unwrap();
    let out = work.path().join("out");
    rumoca::compile_packaged_target(&compiled, case.model, "fmi3", out.clone()).unwrap();
    let root = out.join(case.model);
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let values = work.path().join("values.txt");
    let driver = work.path().join("driver.c");
    fs::write(
        &driver,
        DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@VALUES@", values.to_str().unwrap())
            .replace("@GETTER@", getter)
            .replace("@TYPE@", c_type)
            .replace(
                "@REFERENCE@",
                lifecycle::attribute(
                    xml.split_once(&format!("name=\"{name}\"")).unwrap().1,
                    "valueReference",
                ),
            ),
    )
    .unwrap();
    let binary = work.path().join("quotient-switch-instant");
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    checked_output(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
            .arg(format!("-I{}", headers.display()))
            .args(lifecycle::source_units(&root))
            .arg(&driver)
            .args(["-lm", "-o"])
            .arg(&binary),
        &format!("build the {} driver", case.model),
    );
    checked_output(&mut Command::new(&binary), &format!("step {}", case.model));
    fs::read_to_string(&values)
        .unwrap()
        .lines()
        .map(|line| {
            let (t, value) = line.split_once(' ').unwrap();
            (t.parse().unwrap(), value.parse().unwrap())
        })
        .collect()
}

fn assert_exact_at_every_point(case: &Case, side: &str, trace: &[(f64, f64)]) {
    assert_eq!(trace.len(), 21, "{side} {}: 21 points", case.model);
    let wrong = trace
        .iter()
        .filter(|(t, value)| *value != (case.expected)(*t) as f64)
        .map(|(t, value)| format!("t = {t:?}: {value}, exact {}", (case.expected)(*t)))
        .collect::<Vec<_>>();
    assert!(
        wrong.is_empty(),
        "{side} {}:\n{}",
        case.model,
        wrong.join("\n")
    );
}

#[test]
fn a_component_reports_a_rising_floor_exactly_at_its_switch() {
    let trace = component_trace(&RISING, "k", "fmi3GetInt64", "fmi3Int64");
    assert_exact_at_every_point(&RISING, "C", &trace);
}

#[test]
fn a_component_reports_a_falling_floor_exactly_at_its_switch() {
    let trace = component_trace(&FALLING, "k", "fmi3GetInt64", "fmi3Int64");
    assert_exact_at_every_point(&FALLING, "C", &trace);
}

#[test]
fn a_component_reports_a_truncated_quotient_exactly_at_its_switch() {
    let trace = component_trace(&TRUNCATED, "q", "fmi3GetFloat64", "fmi3Float64");
    assert_exact_at_every_point(&TRUNCATED, "C", &trace);
}

const DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <stdio.h>

int main(void) {
    fmi3Instance m = fmi3InstantiateCoSimulation("instant", "@TOKEN@", NULL, false,
        false, false, false, NULL, 0, NULL, NULL, NULL);
    if (m == NULL) return 1;
    if (fmi3EnterInitializationMode(m, false, 0, 0, true, 1.0) != fmi3OK) return 2;
    if (fmi3ExitInitializationMode(m) != fmi3OK) return 3;
    FILE *out = fopen("@VALUES@", "w");
    if (out == NULL) return 4;
    const fmi3ValueReference reference[] = {@REFERENCE@};
    @TYPE@ value;
    double t = 0.0;
    if (@GETTER@(m, reference, 1, &value, 1) != fmi3OK) return 5;
    fprintf(out, "%.17g %.17g\n", t, (double)value);
    for (int i = 0; i < 20; ++i) {
        fmi3Boolean event, terminate, early;
        double last;
        const double start = 0.05 * i;
        if (fmi3DoStep(m, start, 0.05, true, &event, &terminate, &early, &last) != fmi3OK) return 6;
        if (early || terminate) return 7;
        t = start + 0.05;
        if (@GETTER@(m, reference, 1, &value, 1) != fmi3OK) return 8;
        fprintf(out, "%.17g %.17g\n", t, (double)value);
    }
    fclose(out);
    fmi3FreeInstance(m);
    return 0;
}
"#;
