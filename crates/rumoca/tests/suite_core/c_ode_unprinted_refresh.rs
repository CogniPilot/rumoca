//! c-ode prints an algebraic refresh either as scalar exact assignments or as
//! the shared refresh kernel, which runs the view's blocks and the plan steps
//! that assign through calls the scalar block cannot print. A refresh with
//! neither once rendered an empty `refresh_algebraics`, leaving every output
//! at zero with no error; a call with a run-time Integer argument now prints
//! through the shared refresh, and any refresh neither route prints is refused.

use rumoca::Compiler;
use rumoca_compile::codegen::targets::RenderedTargetFile;

const SOURCE: &str = r#"
package UnprintedRefresh
  function pick
    input Integer n;
    input Real a;
    output Real s;
  protected
    Real v[3];
  algorithm
    for i in 1:3 loop
      v[i] := a * i;
    end for;
    s := v[min(n, 3)];
  end pick;

  model RunTimeInteger "The Integer argument is a parameter the function is not expanded for"
    parameter Integer n = 2;
    input Real u = 1;
    output Real y;
  equation
    y = pick(n, u);
  end RunTimeInteger;

  model StatesOnly "No algebraic or output slot: nothing to refresh"
    Real x(start = 1, fixed = true);
    Real v(start = 0, fixed = true);
  equation
    der(x) = v;
    der(v) = -x;
  end StatesOnly;

  model EvaluatedInteger "The same call with an evaluated Integer argument"
    parameter Integer n = 2 annotation(Evaluate = true);
    input Real u = 1;
    output Real y;
  equation
    y = pick(n, u);
  end EvaluatedInteger;

  model RealExtrema "Real extrema in a state equation"
    Real x(start = 1, fixed = true);
    input Real u = 1;
  equation
    der(x) = min(x, u) - x;
  end RealExtrema;

  function limited
    input Integer n;
    input Real a;
    output Real s;
  algorithm
    s := min(pick(n, a), 1.5);
  end limited;

  model RealExtremumInCall "A Real minimum in the body the shared refresh prints"
    parameter Integer n = 2;
    input Real u = 1;
    output Real y;
  equation
    y = limited(n, u);
  end RealExtremumInCall;

  model Mixed "Real extrema in the rows the shared refresh prints"
    parameter Integer n = 2;
    input Real u = 1;
    output Real y;
    output Real z;
    output Real w;
  equation
    y = pick(n, u);
    z = max(u, 0.3);
    w = min(y, u);
  end Mixed;

  model MixedState "The same with a state"
    parameter Integer n = 2;
    Real x(start = 1, fixed = true);
    input Real u = 1;
    output Real y;
    output Real z;
  equation
    der(x) = -x + y;
    y = pick(n, u);
    z = max(x, u);
  end MixedState;
end UnprintedRefresh;
"#;

fn render_for(target: &str, model: &str) -> Result<Vec<RenderedTargetFile>, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "UnprintedRefresh.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca::render_target_files(&compiled, model, target, None)
        .map_err(|error| format!("{error:#}"))
}

fn render(model: &str) -> Result<Vec<RenderedTargetFile>, String> {
    render_for("c-ode", model)
}

/// The run-time Integer call has no exact scalar assignment and no refresh
/// block, only a plan step that assigns through the call. The shared refresh
/// prints it: compiled, the refresh evaluates `pick` with the `n` it is given.
#[test]
fn a_blockless_assigning_refresh_prints_through_the_shared_refresh() {
    let files = render("UnprintedRefresh.RunTimeInteger").expect("the shared refresh prints");
    let work = tempfile::tempdir().expect("work directory");
    let mut units = Vec::new();
    let mut header = None;
    for file in &files {
        let path = work.path().join(&file.path);
        std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
        std::fs::write(&path, &file.content).unwrap();
        if file.path.ends_with(".c") {
            units.push(path);
        } else if file.path.ends_with("_ode.h") {
            header = Some(path);
        }
    }
    let header = header.expect("rendered c-ode header");
    let stem = header.file_stem().expect("header name").to_string_lossy();
    let prefix = stem.strip_suffix("_ode").expect("an _ode header");
    let driver = RUN_TIME_DRIVER
        .replace("PREFIX", prefix)
        .replace("UPPER", &prefix.to_uppercase());
    let input = work.path().join("driver.c");
    let binary = work.path().join("driver");
    std::fs::write(&input, driver).unwrap();
    let compilation = std::process::Command::new("cc")
        .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
        .arg(format!(
            "-I{}",
            header.parent().expect("header directory").display()
        ))
        .arg(&input)
        .args(&units)
        .args(["-lm", "-o"])
        .arg(&binary)
        .output()
        .expect("run cc");
    assert!(
        compilation.status.success(),
        "{}",
        String::from_utf8_lossy(&compilation.stderr)
    );
    let run = std::process::Command::new(&binary)
        .output()
        .expect("run the driver");
    assert!(run.status.success(), "{run:?}");
    // pick(2, 3) = v[2] = 6 and pick(5, 3) = v[min(5, 3)] = 9.
    assert_eq!(String::from_utf8_lossy(&run.stdout).trim(), "y 6 9");
}

/// Refreshes with u = 3, first at the default n = 2, then at n = 5, and
/// prints y for each.
const RUN_TIME_DRIVER: &str = r#"
#include <stdio.h>
#include <string.h>
#include "PREFIX_ode.h"
static int refresh(double *p, double *y) {
    return PREFIX_init_params(p) != 0 || PREFIX_refresh_algebraics(0.0, y, p) != 0;
}
int main(void) {
    double p[RUMOCA_UPPER_P_LEN], y[RUMOCA_UPPER_Y_LEN] = {0};
    memcpy(p, PREFIX_default_p, sizeof p);
    int n = PREFIX_p_slot("n"), u = PREFIX_p_slot("u"), out = PREFIX_y_slot("y");
    if (n < 0 || u < 0 || out < 0) {
        return 3;
    }
    p[u] = 3.0;
    if (refresh(p, y)) {
        return 2;
    }
    double first = y[out];
    p[n] = 5.0;
    if (refresh(p, y)) {
        return 2;
    }
    printf("y %.17g %.17g\n", first, y[out]);
    return 0;
}
"#;

#[test]
fn the_same_call_with_an_evaluated_integer_prints_its_refresh() {
    let files = render("UnprintedRefresh.EvaluatedInteger").expect("the refresh prints");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.c"))
        .expect("a C unit");
    let refresh = source
        .content
        .split("_refresh_algebraics(double time")
        .nth(1)
        .expect("a refresh function");
    let body = &refresh[..refresh.find("\n}\n").expect("the refresh ends")];
    assert!(body.contains("__out[0]"), "the refresh assigns y:\n{body}");
}

/// cuda-ode prints the same refresh as a staged lane step that calls the
/// function. The model has an output slot and no algebraic slot; the step once
/// printed only for a model with an algebraic slot, leaving `y` unassigned.
#[test]
fn a_lane_refresh_assigns_an_output_of_a_model_without_algebraic_slots() {
    let files =
        render_for("cuda-ode", "UnprintedRefresh.RunTimeInteger").expect("the refresh prints");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.cu"))
        .expect("a CUDA unit");
    let refresh = source
        .content
        .split("_refresh(double time, double *batch_y, const double *batch_p)\n")
        .nth(1)
        .expect("a refresh function");
    let body = &refresh[..refresh.find("\n}\n").expect("the refresh ends")];
    assert!(
        body.contains("batch_y[0] = "),
        "the refresh assigns y:\n{body}"
    );
}

/// A model with only states has no refresh, so the cuda-ode derivative kernel
/// reads the lane's slots in place: no per-lane copy, no refresh call.
#[test]
fn a_lane_derivative_of_a_model_with_only_states_reads_its_slots_in_place() {
    let files = render_for("cuda-ode", "UnprintedRefresh.StatesOnly").expect("the model prints");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.cu"))
        .expect("a CUDA unit");
    assert!(
        source
            .content
            .contains("const double *batch_y = batch_y_in;"),
        "the derivative kernel copies the lane before an empty refresh"
    );
}

/// Clang rejects an unused `static inline` helper in a C unit under
/// `-Werror=unused-function`, and every compiler rejects a call without a
/// definition, so a unit defines a Real extremum helper exactly when it calls
/// it, whichever route prints the call: a scalar row, a kernel row, a typed
/// body, or a step kernel. In a c-ode unit the model decides which helpers
/// are called; `pick` takes an Integer minimum, which needs no helper. An FMI
/// unit takes a maximum to check its communication point and the
/// adaptive step controller takes a minimum for models with states.
#[test]
fn a_unit_defines_exactly_the_real_extremum_helpers_it_calls() {
    for (model, minimum, maximum, has_states) in [
        ("RunTimeInteger", false, false, false),
        ("EvaluatedInteger", false, false, false),
        ("StatesOnly", false, false, true),
        ("RealExtrema", true, false, true),
        ("RealExtremumInCall", true, false, false),
        ("Mixed", true, true, false),
        ("MixedState", false, true, true),
    ] {
        for target in ["c-ode", "fmi2", "fmi3"] {
            let files = render_for(target, &format!("UnprintedRefresh.{model}"))
                .unwrap_or_else(|error| panic!("{target} {model}: {error}"));
            let fmi = target != "c-ode";
            check_helpers(
                target,
                model,
                &files,
                minimum || (fmi && has_states),
                maximum || fmi,
            );
            if target != "fmi2" {
                compile_units(target, model, &files);
            }
        }
    }
}

/// Check each definition and the expected calls across all units.
fn check_helpers(
    target: &str,
    model: &str,
    files: &[RenderedTargetFile],
    minimum: bool,
    maximum: bool,
) {
    for (helper, called) in [("rumoca_real_min(", minimum), ("rumoca_real_max(", maximum)] {
        let calling = files
            .iter()
            .filter(|file| calls_what_it_defines(file, helper))
            .count();
        assert_eq!(calling > 0, called, "{target} {model}: {helper}");
    }
}

/// Whether `file` calls `helper`, which it must define once if so and not at
/// all otherwise.
fn calls_what_it_defines(file: &RenderedTargetFile, helper: &str) -> bool {
    let definition = format!("static inline double {helper}");
    let defined = file.content.matches(&definition).count();
    let called = file.content.matches(helper).count() > defined;
    assert_eq!(defined, usize::from(called), "{}: {helper}", file.path);
    called
}

/// Compile every C unit of `files` with warnings as errors.
fn compile_units(target: &str, model: &str, files: &[RenderedTargetFile]) {
    let work = tempfile::tempdir().expect("work directory");
    let fmi_headers = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    for file in files {
        let path = work.path().join(&file.path);
        std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
        std::fs::write(&path, &file.content).unwrap();
    }
    for file in files.iter().filter(|file| file.path.ends_with(".c")) {
        let compilation = std::process::Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror", "-fsyntax-only"])
            .arg("-I")
            .arg(&fmi_headers)
            .arg(work.path().join(&file.path))
            .output()
            .expect("run cc");
        assert!(
            compilation.status.success(),
            "{target} {model} {}:\n{}",
            file.path,
            String::from_utf8_lossy(&compilation.stderr)
        );
    }
}
