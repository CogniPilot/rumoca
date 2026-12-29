//! Issues #359 and #361: a Co-Simulation communication step is integrated by
//! the component's error-controlled step rule, so a stiff block stays accurate
//! at communication steps far beyond an explicit method's stability limit. The
//! reported PID has a filtered-derivative pole at -100; one classical RK4 step
//! per communication step diverged from `h = 0.03` on while `fmi2DoStep`
//! still returned `fmi2OK`.

use super::*;

mod held_refresh;
mod retained_state;

fn fixed_target(work: &Path, step: f64) -> PathBuf {
    custom_target(work, &format!("fmi_fixed_step = {step}\n"), "")
}

fn custom_target(work: &Path, fields: &str, tables: &str) -> PathBuf {
    let target = work.join("custom-fmi3");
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
                format!("{fields}{manifest}\n{tables}"),
            )
            .unwrap();
        }
    }
    target
}

#[test]
fn adaptive_co_simulation_uses_the_issued_three_two_tableau() {
    let work = tempdir().unwrap();
    let target = custom_target(
        work.path(),
        "",
        concat!(
            "[fmi_co_simulation_accuracy]\n",
            "adaptive_method = \"bogacki_shampine32\"\n",
            "integration_tolerance = 0.001\n",
        ),
    );
    let compiled = rumoca::Compiler::new()
        .model("Plain")
        .compile_str(FIXED_MODELS, "StepProbes.mo")
        .unwrap();
    let output = work.path().join("out");
    rumoca::compile_packaged_target(&compiled, "Plain", target.to_str().unwrap(), output.clone())
        .expect("package adaptive FMI3");
    let root = output.join("Plain");
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let driver = root.join("driver.c");
    let step: f64 = 0.12;
    let expected = 1.0 + step + step.powi(2) / 2.0 + step.powi(3) / 6.0;
    fs::write(
        &driver,
        FIXED_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace(
                "@REFERENCE@",
                lifecycle::attribute(xml.split_once("name=\"x\"").unwrap().1, "valueReference"),
            )
            .replace("@STATUS@", "fmi3OK")
            .replace("@EXPECTED@", &format!("{expected:.17e}")),
    )
    .unwrap();
    run_fmi_driver(&root, &driver, "Plain");
}

#[test]
#[cfg(unix)]
fn co_simulation_discards_a_scan_below_the_current_time_resolution() {
    let work = tempdir().unwrap();
    let target = custom_target(
        work.path(),
        "",
        "[fmi_co_simulation_accuracy]\nmax_root_scan_seconds = 1e-12\n",
    );
    let compiled = rumoca::Compiler::new()
        .model("Crossing")
        .compile_str(FIXED_MODELS, "ScanResolution.mo")
        .unwrap();
    let output = work.path().join("out");
    rumoca::compile_packaged_target(
        &compiled,
        "Crossing",
        target.to_str().unwrap(),
        output.clone(),
    )
    .expect("package FMI3 with a scan cap");
    let root = output.join("Crossing");
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    assert!(xml.contains("<EventIndicator "));
    let driver = root.join("driver.c");
    let source = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <unistd.h>

#define CHECK(condition) do { if (!(condition)) return __LINE__; } while (0)

int main(void) {
    fmi3Instance m = fmi3InstantiateCoSimulation("scan", "@TOKEN@", NULL, false,
        false, false, false, NULL, 0, NULL, NULL, NULL);
    const double start = 1e6;
    CHECK(m != NULL);
    CHECK(fmi3EnterInitializationMode(m, false, 0, start, false, 0) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(m) == fmi3OK);
    const fmi3ValueReference refs[] = {0, @REFERENCE@};
    for (int attempt = 0; attempt < 2; ++attempt) {
        fmi3Boolean event, terminate, early;
        double last, values[2];
        alarm(5);
        fmi3Status status = fmi3DoStep(m, start, 0.125, true, &event, &terminate, &early, &last);
        alarm(0);
        CHECK(status == fmi3Discard);
        CHECK(last == start && !event && !terminate && !early);
        CHECK(fmi3GetFloat64(m, refs, 2, values, 2) == fmi3OK);
        CHECK(values[0] == start && values[1] == 0.0);
    }
    fmi3FreeInstance(m);
    return 0;
}
"#
    .replace(
        "@IDENTIFIER@",
        lifecycle::attribute(&xml, "modelIdentifier"),
    )
    .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
    .replace(
        "@REFERENCE@",
        lifecycle::attribute(xml.split_once("name=\"x\"").unwrap().1, "valueReference"),
    );
    fs::write(&driver, source).unwrap();
    run_fmi_driver(&root, &driver, "Crossing");
}

#[test]
fn modelica_solver_trials_preserve_hybrid_fmi_lifecycle() {
    for solver in ["DormandPrince.step", "BogackiShampine.step", "RK4.step"] {
        check_modelica_solver_lifecycle(solver);
    }
}

fn check_modelica_solver_lifecycle(solver: &str) {
    // Supply the documentation-only base of Rumoca.Simulation without loading the MSL.
    const SOURCE: &str = r#"
package Modelica
  package Icons
    partial package Package end Package;
  end Icons;
end Modelica;

partial model FmiHybridComposition
  import Fmi = Rumoca.Simulation.FMI3;
  import Solver = Rumoca.DifferentialEquations;
  replaceable function step = Solver.DormandPrince.step constrainedby Solver.AcceptedStep;
  function derivative
    extends Fmi.ModelExchange.GetContinuousStateDerivatives;
    input Real rate;
  algorithm
    dx := fill(rate, size(x,1));
  end derivative;
  output Real x(start=0, fixed=true);
  output Integer timed(start=0, fixed=true);
  output Integer roots(start=0, fixed=true);
  output Real prediction[1];
  output Real reached;
protected
  Real rate;
equation
  rate = if timed == 0 then 1 else 2;
  der(x) = rate;
  when sample(0.05, 0.05) then
    timed = pre(timed) + 1;
  end when;
  when x >= 0.05 then
    roots = pre(roots) + 1;
    reinit(x, 0.01);
  end when;
  (prediction,reached,,,) = Fmi.CoSimulation.proposeStep(
    function derivative(rate=rate), function step(),
    0, {x}, 0.01, 0.01, {1e-9}, 1e-6);
end FmiHybridComposition;

model FmiHybridCompositionProbe
  extends FmiHybridComposition(redeclare function step = Rumoca.DifferentialEquations.@SOLVER@);
end FmiHybridCompositionProbe;
"#;
    let model = "FmiHybridCompositionProbe";
    let work = tempdir().unwrap();
    let library = workspace_root().join("modelica");
    let compiled = rumoca::Compiler::new()
        .source_root(library.to_str().unwrap())
        .model(model)
        .compile_str(
            &SOURCE.replace("@SOLVER@", solver),
            "FmiHybridCompositionProbe.mo",
        )
        .unwrap();
    rumoca::compile_packaged_target(&compiled, model, "fmi3", work.path().to_path_buf())
        .expect("package the hybrid Modelica solver probe");
    let root = work.path().join(model);
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    assert_eq!(xml.matches("<ContinuousStateDerivative ").count(), 1);
    assert_eq!(xml.matches("<EventIndicator ").count(), 1);
    let mut driver_source = HYBRID_LIFECYCLE_DRIVER
        .replace(
            "@IDENTIFIER@",
            lifecycle::attribute(&xml, "modelIdentifier"),
        )
        .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"));
    for (marker, name) in [
        ("@ROOTS@", "roots"),
        ("@TIMED@", "timed"),
        ("@STATE@", "x"),
        ("@PREDICTION@", "prediction"),
        ("@REACHED@", "reached"),
    ] {
        let declared = xml.split_once(&format!("name=\"{name}\"")).unwrap().1;
        driver_source =
            driver_source.replace(marker, lifecycle::attribute(declared, "valueReference"));
    }
    let driver = root.join("driver.c");
    fs::write(&driver, driver_source).unwrap();
    // Exercise inlined tensor copies with the wrapping pointer arithmetic
    // used by the hardened Linux build, even outside its development shell.
    let flags: &[&str] = if cfg!(target_os = "linux") {
        &[
            "-O2",
            "-fno-strict-overflow",
            "-U_FORTIFY_SOURCE",
            "-D_FORTIFY_SOURCE=3",
        ]
    } else {
        &[]
    };
    run_fmi_driver_with_flags(&root, &driver, solver, flags);
}

const HYBRID_LIFECYCLE_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <assert.h>
#include <math.h>

static void check_state(fmi3Instance m, fmi3Int64 count, double x, double rate) {
    const fmi3ValueReference ints[] = {@TIMED@, @ROOTS@};
    const fmi3ValueReference reals[] = {@STATE@, @PREDICTION@, @REACHED@};
    fmi3Int64 counts[2];
    double values[3];
    assert(fmi3GetInt64(m, ints, 2, counts, 2) == fmi3OK);
    assert(fmi3GetFloat64(m, reals, 3, values, 3) == fmi3OK);
    assert(counts[0] == count && counts[1] == count);
    assert(fabs(values[0] - x) < 2e-6);
    assert(fabs(values[1] - (x + .01 * rate)) < 2e-6 && values[2] == .01);
}

static void settle(fmi3Instance m, double expected_time) {
    fmi3Boolean update, terminate, nominals, values, scheduled;
    double next;
    unsigned rounds = 0;
    do {
        assert(++rounds < 12);
        assert(fmi3UpdateDiscreteStates(m, &update, &terminate, &nominals, &values,
                                        &scheduled, &next) == fmi3OK && !terminate);
    } while (update);
    assert(scheduled && next == expected_time);
    assert(fmi3EnterContinuousTimeMode(m) == fmi3OK);
}

int main(void) {
    fmi3Instance me = fmi3InstantiateModelExchange("me", "@TOKEN@", NULL, false, false, NULL, NULL);
    assert(me && fmi3EnterInitializationMode(me, false, 0, 0, false, 0) == fmi3OK);
    assert(fmi3ExitInitializationMode(me) == fmi3OK);
    settle(me, .05);
    check_state(me, 0, 0, 1);
    size_t indicators;
    double derivative;
    const double root = .05;
    fmi3Boolean event, terminate;
    assert(fmi3GetNumberOfEventIndicators(me, &indicators) == fmi3OK && indicators == 1);
    assert(fmi3GetContinuousStateDerivatives(me, &derivative, 1) == fmi3OK && derivative == 1);
    assert(fmi3SetTime(me, root) == fmi3OK && fmi3SetContinuousStates(me, &root, 1) == fmi3OK);
    assert(fmi3CompletedIntegratorStep(me, false, &event, &terminate) == fmi3OK && event && !terminate);
    assert(fmi3EnterEventMode(me) == fmi3OK);
    settle(me, .1);
    check_state(me, 1, .01, 2);
    fmi3FreeInstance(me);

    fmi3Instance cs = fmi3InstantiateCoSimulation("cs", "@TOKEN@", NULL, false, false,
        false, false, NULL, 0, NULL, NULL, NULL);
    assert(cs && fmi3EnterInitializationMode(cs, false, 0, 0, false, 0) == fmi3OK);
    assert(fmi3ExitInitializationMode(cs) == fmi3OK);
    fmi3FMUState saved = NULL;
    assert(fmi3GetFMUState(cs, &saved) == fmi3OK);
    for (int pass = 0; pass < 2; ++pass) {
        fmi3Boolean early;
        double last;
        check_state(cs, 0, 0, 1);
        assert(fmi3DoStep(cs, 0, .065, false, &event, &terminate, &early, &last) == fmi3OK);
        assert(!event && !terminate && !early && last == .065);
        check_state(cs, 1, .04, 2);
        if (pass == 0) {
            assert(fmi3SetFMUState(cs, saved) == fmi3OK);
        }
    }
    assert(fmi3FreeFMUState(cs, &saved) == fmi3OK);
    fmi3FreeInstance(cs);
}
"#;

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
        // Two elastic bounces at 1/32 s and 3/32 s each add 1 m/s.
        ("TwoBounces", "fmi3OK", 2.0 - 16.0 * 0.12),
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
    run_fmi_driver_with_flags(root, driver, model, &[]);
}

fn run_fmi_driver_with_flags(root: &Path, driver: &Path, model: &str, flags: &[&str]) {
    let binary = root.join("driver");
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    checked_output(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
            .args(flags)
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

model TwoBounces
  output Real x(start = 0, fixed = true);
  Real h(start = 0.0078125, fixed = true);
equation
  der(h) = x;
  der(x) = -16;
  when h < 0 then
    reinit(h, 0);
    reinit(x, -pre(x));
  end when;
end TwoBounces;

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

#[test]
fn array_parameter_call_is_one_binding_and_recomputes_after_retuning() {
    let compiled = rumoca::Compiler::new()
        .model("AggregateInitialization")
        .compile_str(AGGREGATE_INITIALIZATION, "AggregateInitialization.mo")
        .expect("array-valued parameter binding");
    let work = tempdir().unwrap();
    let fmu = build_named_fmu(work.path(), &compiled, "fmi3", "AggregateInitialization");
    let c = fs::read_to_string(fmu.root.join("sources/model.c")).unwrap();
    let binding = c.split_once("int rmc_apply_updates(").unwrap().1;
    let binding = binding.split_once("Status refresh_parameters(").unwrap().0;
    assert_eq!(binding.matches("int status=rumoca_scalar_pure_").count(), 1);

    let xml = fs::read_to_string(fmu.root.join("modelDescription.xml")).unwrap();
    let reference = |name| {
        let needle = format!("name=\"{name}\"");
        lifecycle::attribute(
            xml.lines().find(|line| line.contains(&needle)).unwrap(),
            "valueReference",
        )
    };
    let driver = work.path().join("aggregate_initialization.c");
    fs::write(
        &driver,
        AGGREGATE_INITIALIZATION_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@SCALE@", reference("scale"))
            .replace("@VALUES@", reference("values"))
            .replace("@DERIVED@", reference("afterTable"))
            .replace("@STATE@", reference("x")),
    )
    .unwrap();
    run_fmi_driver(&fmu.root, &driver, "array parameter binding");
}

const AGGREGATE_INITIALIZATION: &str = r#"
model AggregateInitialization
  function coefficients
    input Real scale;
    output Real values[8];
  algorithm
    for i in 1:8 loop
      values[i] := scale*i+i*i;
    end for;
  end coefficients;
  parameter Real scale=2;
  final parameter Real values[8]=coefficients(scale);
  parameter Real afterTable=values[8]+0.5;
  output Real x(start=0, fixed=true);
equation
  der(x)=afterTable;
end AggregateInitialization;
"#;

const AGGREGATE_INITIALIZATION_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <assert.h>
#include <math.h>

int main(void) {
    fmi3Instance model = fmi3InstantiateCoSimulation("aggregate", "@TOKEN@", NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    assert(model);
    assert(fmi3EnterInitializationMode(model, false, 0, 0, false, 0) == fmi3OK);
    const fmi3ValueReference scale = @SCALE@, state = @STATE@;
    const fmi3ValueReference reads[] = {@VALUES@, @DERIVED@};
    double p = 3.25, expected = 0.0;
    assert(fmi3SetFloat64(model, &scale, 1, &p, 1) == fmi3OK);
    assert(fmi3ExitInitializationMode(model) == fmi3OK);
    for (int i = 0; i < 2; ++i) {
        double values[9], x, last;
        fmi3Boolean event, terminate, early;
        assert(fmi3GetFloat64(model, reads, 2, values, 9) == fmi3OK);
        for (int j = 1; j <= 8; ++j) assert(values[j-1] == p*j + j*j);
        assert(values[8] == p*8 + 64.5);
        assert(fmi3DoStep(model, .125*i, .125, true, &event, &terminate, &early, &last) == fmi3OK);
        expected += values[8] * .125;
        assert(fmi3GetFloat64(model, &state, 1, &x, 1) == fmi3OK);
        assert(fabs(x - expected) < 1e-11);
        if (i == 0) {
            p = 4.75;
            assert(fmi3SetFloat64(model, &scale, 1, &p, 1) == fmi3OK);
        }
    }
    fmi3FreeInstance(model);
}
"#;

/// MLS §8.5 and §16.5: a clock tick reads `pre` at the instant's left limit,
/// so a time relation that switches at the tick's instant is still on its
/// pre-event branch there. Communication steps of 0.5, 0.25 and 0.1 end on
/// the switching instant; 0.04 puts it inside a step.
#[test]
fn co_simulation_clock_tick_reads_pre_at_the_left_limit_of_its_instant() {
    check_pre_at_instant("sample(0.1, 0.1)");
}

/// MLS §3.7.5, §8.5: a scheduled time relation uses the same left
/// limit as the sample clock, including at the end of a communication step.
#[test]
fn co_simulation_time_relation_reads_pre_at_the_left_limit_of_its_instant() {
    check_pre_at_instant("{time >= 0.5, time >= 0.6}");
}

fn check_pre_at_instant(trigger: &str) {
    let work = tempdir().expect("clock tick left-limit work directory");
    let model = "PreAtTick";
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(&pre_at_tick_model(trigger), "PreAtTick.mo")
        .unwrap();
    let output = work.path().join("out");
    rumoca::compile_packaged_target(&compiled, model, "fmi3", output.clone())
        .expect("package clock tick left-limit FMI3");
    let root = output.join(model);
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
        PRE_AT_TICK_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@HELD@", reference("held"))
            .replace("@RELEASED@", reference("released")),
    )
    .unwrap();
    run_fmi_driver(&root, &driver, model);
}

/// Reads both sides of a relation that switches at 0.5 whenever `trigger` does.
fn pre_at_tick_model(trigger: &str) -> String {
    format!(
        r#"
model PreAtTick
  Real rising = if time >= 0.5 then 1 else 0;
  Real falling = if time < 0.5 then 1 else 0;
  discrete Real held(start = 0, fixed = true);
  discrete Real released(start = 1, fixed = true);
equation
  when {trigger} then
    held = pre(rising);
    released = pre(falling);
  end when;
end PreAtTick;
"#
    )
}

const PRE_AT_TICK_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <stdio.h>

#define CHECK(condition) do { if (!(condition)) { fprintf(stderr, "check failed at %d (h=%g, t=%.17g)\n", __LINE__, h, t); return __LINE__; } } while (0)

static int run(double h) {
    const fmi3ValueReference refs[] = {@HELD@, @RELEASED@};
    double t = 0.0, values[2], last;
    fmi3Boolean event, terminate, early;
    fmi3Instance m = fmi3InstantiateCoSimulation("pre-at-tick", "@TOKEN@", NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    CHECK(m != NULL);
    CHECK(fmi3EnterInitializationMode(m, false, 0, 0, true, 1.0) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(m) == fmi3OK);
    while (t < 0.75) {
        CHECK(fmi3DoStep(m, t, h, true, &event, &terminate, &early, &last) == fmi3OK);
        t = last;
        CHECK(fmi3GetFloat64(m, refs, 2, values, 2) == fmi3OK);
        /* The tick at 0.5 reads the pre-event branch; 0.6 is the first to
           read the new one. */
        int switched = t > 0.6 - 1e-9;
        CHECK(values[0] == (switched ? 1.0 : 0.0));
        CHECK(values[1] == (switched ? 0.0 : 1.0));
    }
    fmi3FreeInstance(m);
    return 0;
}

int main(void) {
    const double steps[] = {0.5, 0.25, 0.1, 0.04};
    for (int k = 0; k < 4; ++k) {
        int failed = run(steps[k]);
        if (failed) return failed;
    }
    return 0;
}
"#;

#[test]
fn simulation_examples_restore_and_continue_bit_for_bit() {
    for model in [
        "Rumoca.Simulation.Examples.DrifterInCurrent",
        "Rumoca.Simulation.Examples.BallsCollide",
    ] {
        check_example_continuation(model);
    }
}

fn check_example_continuation(model: &str) {
    let root = workspace_root();
    let msl = std::env::var_os("MODELICAPATH")
        .and_then(|raw| std::env::split_paths(&raw).next())
        .filter(|path| path.is_dir())
        .unwrap_or_else(|| root.join("target/msl/ModelicaStandardLibrary-4.1.0"));
    assert!(
        msl.is_dir(),
        "the ECS replay gate requires pinned MSL 4.1.0"
    );
    let compiled = rumoca::Compiler::new()
        .source_root(root.join("modelica/Rumoca").to_str().unwrap())
        .source_root(msl.join("Modelica 4.1.0").to_str().unwrap())
        .source_root(msl.join("ModelicaServices 4.1.0").to_str().unwrap())
        .model(model)
        .compile_file(
            root.join("modelica/Rumoca/Simulation/Examples/package.mo")
                .to_str()
                .unwrap(),
        )
        .unwrap_or_else(|error| panic!("compile {model}: {error:?}"));
    let work = tempdir().expect("ECS replay work directory");
    // EarthWorld includes site names and the local time zone in its parameters.
    let target = custom_target(
        work.path(),
        "",
        "[fmi_deployment]\ninterfaces = \"co-simulation\"\nvariable_kinds = [\"Real\", \"Integer\", \"Enumeration\", \"Boolean\", \"String\"]\nfmu_state = true\nserialize_fmu_state = true\n",
    );
    let published = rumoca::compile_packaged_target(
        &compiled,
        model,
        target.to_str().unwrap(),
        work.path().join("out"),
    )
    .unwrap_or_else(|error| panic!("package {model} for replay: {error:#}"));
    let (package, _) = published_fmu_paths(&published);
    let xml = fs::read_to_string(package.join("modelDescription.xml")).unwrap();
    assert!(xml.contains("canGetAndSetFMUState=\"true\""));
    assert!(xml.contains("canSerializeFMUState=\"true\""));
    let driver = package.join("replay-driver.c");
    fs::write(
        &driver,
        EXAMPLE_REPLAY_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken")),
    )
    .unwrap();
    run_fmi_driver(package, &driver, model);
}

const EXAMPLE_REPLAY_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <assert.h>
#include <stdlib.h>
#include <string.h>

static fmi3FMUState capture(fmi3Instance instance) {
    fmi3FMUState state = NULL;
    assert(fmi3GetFMUState(instance, &state) == fmi3OK);
    return state;
}

static fmi3Byte* serialize(fmi3Instance instance, fmi3FMUState state, size_t* size) {
    assert(fmi3SerializedFMUStateSize(instance, state, size) == fmi3OK);
    fmi3Byte* bytes = malloc(*size);
    assert(bytes != NULL);
    assert(fmi3SerializeFMUState(instance, state, bytes, *size) == fmi3OK);
    return bytes;
}

static void advance(fmi3Instance instance, double time, double step) {
    fmi3Boolean event, terminate, early;
    double last;
    assert(fmi3DoStep(instance, time, step, false, &event, &terminate, &early, &last) == fmi3OK);
    assert(!event && !terminate && !early && last == time + step);
}

int main(void) {
    const double step = 0.01;
    fmi3Instance instance = fmi3InstantiateCoSimulation("ecs-replay", "@TOKEN@", NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    assert(instance != NULL);
    assert(fmi3EnterInitializationMode(instance, true, 1e-9, 0, false, 0) == fmi3OK);
    assert(fmi3ExitInitializationMode(instance) == fmi3OK);

    advance(instance, 0, step);
    fmi3FMUState checkpoint = capture(instance);
    advance(instance, step, step);
    fmi3FMUState first = capture(instance);
    size_t first_size;
    fmi3Byte* first_bytes = serialize(instance, first, &first_size);

    assert(fmi3SetFMUState(instance, checkpoint) == fmi3OK);
    advance(instance, step, step);
    fmi3FMUState second = capture(instance);
    size_t second_size;
    fmi3Byte* second_bytes = serialize(instance, second, &second_size);

    assert(second_size == first_size);
    assert(memcmp(first_bytes, second_bytes, first_size) == 0);
    free(first_bytes);
    free(second_bytes);
    assert(fmi3FreeFMUState(instance, &checkpoint) == fmi3OK);
    assert(fmi3FreeFMUState(instance, &first) == fmi3OK);
    assert(fmi3FreeFMUState(instance, &second) == fmi3OK);
    fmi3FreeInstance(instance);
    return 0;
}
"#;
