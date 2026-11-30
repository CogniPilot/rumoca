//! Issues #359 and #361: a Co-Simulation communication step is integrated by
//! the component's error-controlled step rule, so a stiff block stays accurate
//! at communication steps far beyond an explicit method's stability limit. The
//! reported PID has a filtered-derivative pole at -100; one classical RK4 step
//! per communication step diverged from `h = 0.03` on while `fmi2DoStep`
//! still returned `fmi2OK`.

use super::*;

#[test]
fn fixed_co_simulation_bounds_substeps_and_stops_at_events() {
    let work = tempdir().expect("fixed Co-Simulation work directory");
    let target = work.path().join("fixed-fmi3");
    fs::create_dir(&target).unwrap();
    let builtin = workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi3");
    for entry in fs::read_dir(builtin).unwrap() {
        let entry = entry.unwrap();
        if entry.path().extension().is_some_and(|ext| ext == "jinja") {
            fs::copy(entry.path(), target.join(entry.file_name())).unwrap();
        }
        if entry.file_name() == "target.toml" {
            let manifest = fs::read_to_string(entry.path()).unwrap();
            fs::write(
                target.join("target.toml"),
                format!("fmi_fixed_step = 0.05\n{manifest}"),
            )
            .unwrap();
        }
    }

    for (model, status, expected) in [
        (
            "Plain",
            "fmi3OK",
            heun_growth(0.05).powi(2) * heun_growth(0.02),
        ),
        (
            "Sampled",
            "fmi3OK",
            2.0 * heun_growth(0.05) * heun_growth(0.005),
        ),
        ("Crossing", "fmi3OK", 0.215),
        (
            "AcceptedGuard",
            "fmi3OK",
            heun_growth(-0.05).powi(2) * heun_growth(-0.02),
        ),
        ("NonfinitePredictor", "fmi3Discard", 0.0),
    ] {
        let compiled = rumoca::Compiler::new()
            .model(model)
            .compile_str(FIXED_MODELS, "FixedStepProbes.mo")
            .unwrap();
        let output = work.path().join(format!("output-{model}"));
        rumoca::compile_packaged_target(&compiled, model, target.to_str().unwrap(), output.clone())
            .expect("package fixed-step FMI3");
        let root = output.join(model);
        let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
        let token = lifecycle::attribute(&xml, "instantiationToken");
        let named_x = xml.split_once("name=\"x\"").expect("declared state").1;
        let reference = lifecycle::attribute(named_x, "valueReference");
        let driver = root.join("driver.c");
        fs::write(
            &driver,
            FIXED_DRIVER
                .replace(
                    "@IDENTIFIER@",
                    lifecycle::attribute(&xml, "modelIdentifier"),
                )
                .replace("@TOKEN@", token)
                .replace("@REFERENCE@", reference)
                .replace("@STATUS@", status)
                .replace("@EXPECTED@", &format!("{expected:.17e}")),
        )
        .unwrap();
        let binary = root.join("driver");
        let headers = workspace_root()
            .join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
        checked_output(
            Command::new("cc")
                .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
                .arg(format!("-I{}", headers.display()))
                .args(lifecycle::source_units(&root))
                .arg(driver)
                .args(["-lm", "-o"])
                .arg(&binary),
            &format!("build fixed-step {model} driver"),
        );
        checked_output(
            &mut Command::new(binary),
            &format!("execute fixed-step {model} driver"),
        );
    }
}

fn heun_growth(step: f64) -> f64 {
    1.0 + step + 0.5 * step * step
}

const FIXED_MODELS: &str = r#"
model Plain
  output Real x(start = 1.0, fixed = true);
equation
  der(x) = x;
end Plain;

model Sampled
  output Real x(start = 1.0, fixed = true);
equation
  der(x) = x;
  when sample(0.065, 1) then
    reinit(x, 2);
  end when;
end Sampled;

model Crossing
  output Real x(start = 0, fixed = true);
equation
  der(x) = if x < 0.025 then 1 else 2;
end Crossing;

model AcceptedGuard
  output Real x(start = 1.0, fixed = true);
equation
  der(x) = -x;
  assert(noEvent(time >= 0.06 or x > 0.951), "check the corrected substep");
end AcceptedGuard;

model NonfinitePredictor
  output Real x(start = 0, fixed = true);
equation
  der(x) = 100 * sqrt(1 - x);
end NonfinitePredictor;
"#;

const FIXED_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <math.h>
#include <stdio.h>

#define CHECK(condition) do { if (!(condition)) return __LINE__; } while (0)

int main(void) {
    fmi3Instance m = fmi3InstantiateCoSimulation("fixed", "@TOKEN@", NULL, false,
        false, false, false, NULL, 0, NULL, NULL, NULL);
    CHECK(m != NULL);
    CHECK(fmi3EnterInitializationMode(m, false, 0, 0, false, 0) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(m) == fmi3OK);
    fmi3Boolean event_needed, terminate, early_return;
    double last_time;
    const fmi3Status status = fmi3DoStep(m, 0, 0.12, true, &event_needed, &terminate,
        &early_return, &last_time);
    CHECK(status == @STATUS@);
    CHECK(last_time == (status == fmi3OK ? 0.12 : 0.0));
    CHECK(!event_needed && !terminate && !early_return);
    const fmi3ValueReference vr = @REFERENCE@;
    double x;
    CHECK(fmi3GetFloat64(m, &vr, 1, &x, 1) == fmi3OK);
    CHECK(fmi3Terminate(m) == fmi3OK);
    fmi3FreeInstance(m);
    if (fabs(x - @EXPECTED@) > 1e-12) {
        fprintf(stderr, "Expected %.17g, received %.17g\n", @EXPECTED@, x);
        return 1;
    }
    return 0;
}
"#;

#[test]
fn packaged_fmi_co_simulation_steps_a_stiff_pid_within_tolerance() {
    if !conformance_prerequisites_are_available() {
        return;
    }
    assert_pinned_fmpy();
    let standards = standard_roots();
    let work = tempdir().expect("co-simulation step work directory");
    let driver = work.path().join("co_simulation_step.py");
    fs::write(&driver, DRIVER).expect("write independent importer driver");
    let compiled = rumoca::Compiler::new()
        .model("PID")
        .compile_str(PID_MODEL, "PID.mo")
        .expect("compile the reported stiff PID");
    for (target, standard) in [("fmi2", &standards.0), ("fmi3", &standards.1)] {
        let fmu = build_named_fmu(work.path(), &compiled, target, "PID");
        validate_source_package(&fmu, standard);
        checked_output(
            Command::new("python3").arg(&driver).arg(&fmu.archive),
            &format!("step {target} PID through coarse communication steps"),
        );
    }
}

const PID_MODEL: &str = r#"
block PID
  parameter Real Kp = 1;
  parameter Real Ki = 0.1;
  parameter Real Kd = 0.01;
  parameter Real Tf = 0.01;
  input Real u;
  output Real y;
  Real xi(start = 0, fixed = true);
  Real xd(start = 0, fixed = true);
equation
  der(xi) = u;
  der(xd) = (u - xd) / Tf;
  y = Kp * u + Ki * xi + Kd * (u - xd) / Tf;
end PID;
"#;

const DRIVER: &str = r#"
import math
import sys
from fmpy import simulate_fmu

# |h * lambda| from 1 to 50: RK4 alone is stable only up to about 2.785.
for h in [0.01, 0.02, 0.03, 0.05, 0.1, 0.25, 0.5]:
    trace = simulate_fmu(sys.argv[1], fmi_type='CoSimulation', start_time=0.0,
        stop_time=1.0, output_interval=h, start_values={'u': 1.0}, output=['y'])
    assert trace[-1]['time'] >= 1.0 - 1e-9, (h, trace[-1]['time'])
    for row in trace:
        t = float(row['time'])
        exact = 1.0 + 0.1 * t + math.exp(-100.0 * t)
        assert abs(row['y'] - exact) < 1e-4, (h, t, row['y'], exact)
"#;
