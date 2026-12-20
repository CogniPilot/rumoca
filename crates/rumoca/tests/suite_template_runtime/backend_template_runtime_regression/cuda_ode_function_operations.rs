//! Typed function regions rendered and executed by CUDA lane kernels.

use super::{rendered_model_target, run_checked};
use rumoca::Compiler;
use std::{fs, process::Command};

const SOURCE: &str = include_str!("../../fixtures/function_guarded_loops/LazyAssignment.mo");

fn compiled(model: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "LazyAssignment.mo")
        .expect("the compiler accepts the model")
}

#[test]
fn cuda_lane_preserves_conditionally_assigned_locals() {
    let (directory, files) =
        rendered_model_target(&compiled("LazyOrderedOnly"), "LazyOrderedOnly", "cuda-ode");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.cu"))
        .expect("CUDA source");
    let harness = directory.path().join("ordered.cpp");
    fs::write(
        &harness,
        format!(
            r#"
#include <cassert>
struct Dim3 {{ int x; }};
static Dim3 blockIdx={{0}}, blockDim={{1}}, threadIdx={{0}};
#define __global__
#define __host__
#define __device__
#include {:?}
int main() {{
    double y[LAZYORDEREDONLY_Y_LEN], p[LAZYORDEREDONLY_P_LEN], out[1];
    static double workspace[LAZYORDEREDONLY_TYPED_WORKSPACE_BYTES / sizeof(double) + 1];
    LazyOrderedOnly_typed_workspace_attach(workspace);
    int status = -1;
    LazyOrderedOnly_load_starts_batch(y, p, LAZYORDEREDONLY_Y_LEN, LAZYORDEREDONLY_P_LEN, 1);
    LazyOrderedOnly_initialize_batch(0, y, p, &status, LAZYORDEREDONLY_Y_LEN, LAZYORDEREDONLY_P_LEN, 1);
    assert(status == 0 && y[0] == 100.0);
    p[2] = 0.0;
    LazyOrderedOnly_rhs_batch(0, y, p, out, &status, LAZYORDEREDONLY_Y_LEN, LAZYORDEREDONLY_P_LEN, 1, 1);
    assert(status == 0 && y[0] == 3.0);
    p[0] = -1.0;
    LazyOrderedOnly_rhs_batch(0, y, p, out, &status, LAZYORDEREDONLY_Y_LEN, LAZYORDEREDONLY_P_LEN, 1, 1);
    assert(status == 0 && y[0] == -1.0);
}}
"#,
            source.path
        ),
    )
    .expect("write ordered-region harness");
    let executable = directory.path().join("ordered");
    run_checked(
        Command::new("c++")
            .args(["-std=c++17", "-Wall", "-Wextra", "-Werror"])
            .arg(&harness)
            .arg("-o")
            .arg(&executable),
        "compile the ordered CUDA region in CPU emulation",
    );
    run_checked(&mut Command::new(executable), "run the ordered CUDA region");
}

#[test]
fn a_function_without_assigned_state_still_renders() {
    let files =
        rumoca::render_target_files(&compiled("LazyBodyOnly"), "LazyBodyOnly", "cuda-ode", None)
            .expect("a body of plain operations is printed");
    assert!(
        files
            .iter()
            .any(|file| file.content.contains("rumoca_pure_"))
    );
}

#[test]
fn cuda_lane_publishes_nan_for_a_failed_wide_call() {
    let model = Compiler::new()
        .model("WideFailure")
        .compile_str(
            r#"
function WideValues
  input Real x;
  output Real y[64];
algorithm
  assert(x >= 0, "negative x");
  for i in 1:64 loop
    y[i] := x * i;
  end for;
end WideValues;

model WideFailure
  Real x(start=1, fixed=true);
  Real v[64];
equation
  v = WideValues(x);
  der(x) = v[64];
end WideFailure;
"#,
            "WideFailure.mo",
        )
        .expect("the compiler accepts the checked call");
    let (directory, files) = rendered_model_target(&model, "WideFailure", "cuda-ode");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.cu"))
        .expect("CUDA source");
    assert!(
        source
            .content
            .contains("for (size_t i = 0; i < 64; ++i) __result[i] = NAN;")
    );
    let harness = directory.path().join("wide.cpp");
    fs::write(
        &harness,
        format!(
            r#"
#include <cassert>
#include <cmath>
#include <cstring>
struct Dim3 {{ int x; }};
static Dim3 blockIdx{{0}}, blockDim{{1}}, threadIdx{{0}};
#define __global__
#define __host__
#define __device__
#include {:?}
int main() {{
    constexpr int ny = WIDEFAILURE_Y_LEN, np = WIDEFAILURE_P_LEN, nx = WIDEFAILURE_STATE_COUNT;
    double y[ny], p[np], out[nx];
    static double workspace[WIDEFAILURE_TYPED_WORKSPACE_BYTES / sizeof(double) + 1];
    WideFailure_typed_workspace_attach(workspace);
    int status = -1;
    WideFailure_load_starts_batch(y, p, ny, np, 1);
    WideFailure_initialize_batch(0.0, y, p, &status, ny, np, 1);
    assert(status == 0);
    WideFailure_rhs_batch(0.0, y, p, out, &status, ny, np, nx, 1);
    assert(status == 0 && out[0] == 64.0);
    assert(std::strcmp(WideFailure_y_names[0], "x") == 0);
    y[0] = -1.0;
    WideFailure_rhs_batch(0.0, y, p, out, &status, ny, np, nx, 1);
    assert(status != 0 && std::isnan(out[0]));
}}
"#,
            source.path
        ),
    )
    .expect("write wide-call harness");
    let executable = directory.path().join("wide");
    run_checked(
        Command::new("c++")
            .args(["-std=c++17", "-Wall", "-Wextra", "-Werror"])
            .arg(&harness)
            .arg("-o")
            .arg(&executable),
        "compile the wide CUDA call in CPU emulation",
    );
    run_checked(&mut Command::new(executable), "run the wide CUDA call");
}
