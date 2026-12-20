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
            .any(|file| file.content.contains("LazyBodyOnly_pure_"))
    );
}
