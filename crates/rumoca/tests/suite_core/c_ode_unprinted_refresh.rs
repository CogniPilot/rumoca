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

  model EvaluatedInteger "The same call with an evaluated Integer argument"
    parameter Integer n = 2 annotation(Evaluate = true);
    input Real u = 1;
    output Real y;
  equation
    y = pick(n, u);
  end EvaluatedInteger;
end UnprintedRefresh;
"#;

fn render(model: &str) -> Result<Vec<RenderedTargetFile>, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "UnprintedRefresh.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca::render_target_files(&compiled, model, "c-ode", None)
        .map_err(|error| format!("{error:#}"))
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
