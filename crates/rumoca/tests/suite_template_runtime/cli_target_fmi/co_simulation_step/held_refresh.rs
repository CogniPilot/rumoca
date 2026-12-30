//! ME-NUM-011: an algebraic refresh that is a function of parameters alone
//! is not repeated by the event entry, pass and commit bookkeeping.
//! ME-CLOCK-001: the same component runs its steps as clocked tick steps; the
//! step sizes cover a tick at the step's end, a tick inside the step (a
//! tick-free remainder follows), several ticks in one step and a parameter
//! set between steps (both run the general step).
use super::*;

const HELD_REFRESH_MODEL: &str = r#"
model HeldRefresh
  parameter Real k = 2;
  discrete Real x(start = 1, fixed = true);
  Real y = k * x;
  Real z = y + 1;
equation
  when sample(0.1, 0.1) then
    x = pre(x) + 1;
  end when;
end HeldRefresh;
"#;

const HELD_REFRESH_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <math.h>
#include <stdio.h>

#define CHECK(condition) do { if (!(condition)) { fprintf(stderr, "check failed at %d (h=%g, t=%.17g)\n", __LINE__, h, t); return __LINE__; } } while (0)

static int run(double h) {
    const fmi3ValueReference refs[] = {@X@, @Y@, @Z@}, gain = @K@;
    double t = 0.0, values[3], last, k = 2.0;
    fmi3Boolean event, terminate, early;
    fmi3Instance m = fmi3InstantiateCoSimulation("held-refresh", "@TOKEN@", NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    CHECK(m != NULL);
    CHECK(fmi3EnterInitializationMode(m, false, 0, 0, true, 1.0) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(m) == fmi3OK);
    while (t < 0.75) {
        CHECK(fmi3DoStep(m, t, h, true, &event, &terminate, &early, &last) == fmi3OK);
        t = last;
        CHECK(fmi3GetFloat64(m, refs, 3, values, 3) == fmi3OK);
        /* Ticks at 0.1, 0.2, ... up to and including t. */
        double ticks = floor(t / 0.1 + 1e-9);
        CHECK(values[0] == 1.0 + ticks);
        CHECK(values[1] == k * values[0]);
        CHECK(values[2] == values[1] + 1.0);
        /* A tunable parameter set between steps invalidates the refresh the
           last step left current (ME-NUM-011). */
        if (k == 2.0 && t >= 0.4) {
            k = 3.0;
            CHECK(fmi3SetFloat64(m, &gain, 1, &k, 1) == fmi3OK);
        }
    }
    fmi3FreeInstance(m);
    return 0;
}

int main(void) {
    const double steps[] = {0.1, 0.05, 0.04, 0.3};
    for (int k = 0; k < 4; ++k) {
        int failed = run(steps[k]);
        if (failed) return failed;
    }
    return 0;
}
"#;

fn packaged(source: &str, model: &str, work: &std::path::Path) -> std::path::PathBuf {
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap();
    let output = work.join("out");
    rumoca::compile_packaged_target(&compiled, model, "fmi3", output.clone())
        .expect("package FMI3 co-simulation");
    output.join(model)
}

#[test]
fn a_parameter_function_refresh_runs_once_per_tick_and_publishes_each_tick() {
    let work = tempdir().expect("held refresh work directory");
    let model = "HeldRefresh";
    let root = packaged(HELD_REFRESH_MODEL, model, work.path());
    let source = fs::read_to_string(root.join("sources/model.c")).unwrap();
    assert!(
        source.contains("ME-NUM-011"),
        "the held refresh proof was not issued"
    );
    assert!(
        source.contains("rmc_clocked_tick"),
        "the clocked tick step was not issued"
    );
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let reference = |name: &str| {
        lifecycle::attribute(
            xml.split_once(&format!("name=\"{name}\"")).unwrap().1,
            "valueReference",
        )
    };
    let driver = root.join("driver.c");
    fs::write(
        &driver,
        HELD_REFRESH_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@X@", reference("x"))
            .replace("@Y@", reference("y"))
            .replace("@Z@", reference("z"))
            .replace("@K@", reference("k")),
    )
    .unwrap();
    run_fmi_driver(&root, &driver, model);
}

#[test]
fn a_time_reading_refresh_keeps_every_event_refresh() {
    let work = tempdir().expect("time refresh work directory");
    let model = super::pre_at_tick_model("sample(0.1, 0.1)");
    let root = packaged(&model, "PreAtTick", work.path());
    let source = fs::read_to_string(root.join("sources/model.c")).unwrap();
    assert!(!source.contains("ME-NUM-011"));
    assert!(!source.contains("rmc_clocked_tick"));
}
