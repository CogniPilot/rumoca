//! Issues #359 and #361: a Co-Simulation communication step is integrated by
//! the component's error-controlled step rule, so a stiff block stays accurate
//! at communication steps far beyond an explicit method's stability limit. The
//! reported PID has a filtered-derivative pole at -100; one classical RK4 step
//! per communication step diverged from `h = 0.03` on while `fmi2DoStep`
//! still returned `fmi2OK`.

use super::*;

fn fixed_target(work: &Path, step: f64) -> PathBuf {
    let target = work.join("fixed-fmi3");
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
                format!("fmi_fixed_step = {step}\n{manifest}"),
            )
            .unwrap();
        }
    }
    target
}

#[test]
fn fixed_co_simulation_bounds_substeps_and_stops_at_events() {
    let work = tempdir().expect("fixed Co-Simulation work directory");
    let target = fixed_target(work.path(), 0.05);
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
        run_fmi_driver(&root, &driver, model);
    }
}

#[test]
fn fixed_co_simulation_joins_state_crossing_found_by_clock_lookahead() {
    const SOURCE: &str = r#"
model ClockLookahead
  parameter Real crossing = 0.00390625000000004;
  output Real x(start=0, fixed=true);
  output Integer clocks(start=0, fixed=true);
  output Integer crossings(start=0, fixed=true);
equation
  der(x) = 1;
  when sample(0.00390625, 0.00390625) then
    clocks = pre(clocks) + 1;
  end when;
  when x > crossing then
    crossings = pre(crossings) + 1;
  end when;
end ClockLookahead;
"#;
    let work = tempdir().unwrap();
    let target = fixed_target(work.path(), 0.0009765625);
    let compiled = rumoca::Compiler::new()
        .model("ClockLookahead")
        .compile_str(SOURCE, "ClockLookahead.mo")
        .unwrap();
    let out = work.path().join("out");
    rumoca::compile_packaged_target(
        &compiled,
        "ClockLookahead",
        target.to_str().unwrap(),
        out.clone(),
    )
    .unwrap();
    let root = out.join("ClockLookahead");
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let reference = |name: &str| {
        lifecycle::attribute(
            xml.split_once(&format!("name=\"{name}\"")).unwrap().1,
            "valueReference",
        )
    };
    let driver = work.path().join("driver.c");
    fs::write(
        &driver,
        LOOKAHEAD_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@CLOCKS@", reference("clocks"))
            .replace("@CROSSINGS@", reference("crossings"))
            .replace("@THRESHOLD@", reference("crossing")),
    )
    .unwrap();
    run_fmi_driver(&root, &driver, "ClockLookahead");
}

#[test]
fn direct_cs_trial_replays_algebraics_after_a_nonfinite_stage() {
    // At h=0.015 the first Dormand-Prince attempt overshoots x=1, but
    // the exact solution at the requested endpoint is still below it.
    const SOURCE: &str = r#"
model TrialReplay
  input Real force = 100;
  output Real x(start=0, fixed=true);
  output Real filtered;
  output Real drive;
  Real scale;
equation
  scale = sqrt(force^2);
  drive = scale * sqrt(1-x);
  der(x) = drive;
  filtered = 2*drive + x;
end TrialReplay;
"#;
    let work = tempdir().unwrap();
    let model = "TrialReplay";
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(SOURCE, "TrialReplay.mo")
        .unwrap();
    rumoca::compile_packaged_target(&compiled, model, "fmi3", work.path().to_path_buf())
        .expect("package the FMI trial replay probe");
    let root = work.path().join(model);
    let generated = fs::read_to_string(root.join("sources").join("model.c")).unwrap();
    assert!(generated.contains("first ? 0 : sizeof(runs)"));
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let x = xml.split_once("name=\"x\"").unwrap().1;
    let driver = root.join("driver.c");
    fs::write(
        &driver,
        TRIAL_REPLAY_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@X@", lifecycle::attribute(x, "valueReference")),
    )
    .unwrap();
    run_fmi_driver(&root, &driver, model);
}

const TRIAL_REPLAY_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <assert.h>
#include <math.h>

int main(void) {
    fmi3Instance m = fmi3InstantiateCoSimulation("trial-replay", "@TOKEN@", NULL, false, false,
        false, false, NULL, 0, NULL, NULL, NULL);
    assert(m && fmi3EnterInitializationMode(m, true, 1e-9, 0, false, 0) == fmi3OK);
    assert(fmi3ExitInitializationMode(m) == fmi3OK);
    fmi3Boolean event, terminate, early;
    double last, x;
    const fmi3ValueReference ref = @X@;
    assert(fmi3DoStep(m, 0, .015, true, &event, &terminate, &early, &last) == fmi3OK);
    assert(!event && !terminate && !early && last == .015);
    assert(fmi3GetFloat64(m, &ref, 1, &x, 1) == fmi3OK && fabs(x - .9375) < 2e-8);
    fmi3FreeInstance(m);
}
"#;

fn run_fmi_driver(root: &Path, driver: &Path, model: &str) {
    let binary = root.join("driver");
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    checked_output(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
            .arg(format!("-I{}", headers.display()))
            .args(lifecycle::source_units(root))
            .arg(driver)
            .args(["-lm", "-o"])
            .arg(&binary),
        &format!("build {model} FMI driver"),
    );
    checked_output(
        &mut Command::new(binary),
        &format!("execute {model} FMI driver"),
    );
}

const LOOKAHEAD_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <stdio.h>

#define CHECK(condition) do { if (!(condition)) { fprintf(stderr, "check failed at %d\n", __LINE__); return __LINE__; } } while (0)

static int check(double crossing, int joined) {
    const fmi3ValueReference threshold = @THRESHOLD@;
    const fmi3ValueReference refs[] = {@CLOCKS@, @CROSSINGS@};
    const double tick = 0.00390625;
    fmi3Instance m = fmi3InstantiateCoSimulation("clock-lookahead", "@TOKEN@", NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    CHECK(m != NULL);
    CHECK(fmi3EnterInitializationMode(m, false, 0, 0, true, 0.0078125) == fmi3OK);
    CHECK(fmi3SetFloat64(m, &threshold, 1, &crossing, 1) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(m) == fmi3OK);
    fmi3Boolean event, terminate, early;
    double last;
    fmi3Int64 values[2];
    CHECK(fmi3DoStep(m, 0, tick, true, &event, &terminate, &early, &last) == fmi3OK);
    CHECK(last == tick && !event && !terminate && !early);
    CHECK(fmi3GetInt64(m, refs, 2, values, 2) == fmi3OK);
    CHECK(values[0] == 1 && values[1] == joined);
    CHECK(fmi3DoStep(m, tick, tick, true, &event, &terminate, &early, &last) == fmi3OK);
    CHECK(last == 2*tick && !event && !terminate && !early);
    CHECK(fmi3GetInt64(m, refs, 2, values, 2) == fmi3OK);
    CHECK(values[0] == 2 && values[1] == 1);
    fmi3FreeInstance(m);
    return 0;
}

int main(void) {
    int first = check(0.00390625000000004, 1);
    return first ? first : check(0.00439453125, 0);
}
"#;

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
