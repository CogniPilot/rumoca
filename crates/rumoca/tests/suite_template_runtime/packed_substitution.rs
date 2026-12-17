use rumoca::Compiler;
use rumoca_compile::codegen::targets::RenderedTargetFile;
use std::{fs, path::Path, process::Command};

const SOURCE: &str = r#"
function packedOrIdentity
  input Real factor[10];
  input Integer columns[10];
  input Integer ends[4];
  input Real inverse[4];
  input Real rhs[4];
  input Boolean solve;
  output Real result[4];
algorithm
  if solve then
    result := BLAS.solveLD(factor, columns, ends, inverse, rhs);
  else
    result := rhs;
  end if;
end packedOrIdentity;

model PackedRoute
  constant Integer columns[10] = {1,1,2,1,2,3,1,2,3,4};
  constant Integer ends[4] = {1,3,6,10};
  input Integer runtimeColumns[10];
  input Boolean solve;
  input Real factor[10];
  input Real inverse[4];
  input Real rhs[4];
  output Real specialized[4];
  output Real generic[4];
equation
  specialized = packedOrIdentity(factor, columns, ends, inverse, rhs, solve);
  generic = packedOrIdentity(factor, runtimeColumns, ends, inverse, rhs, solve);
end PackedRoute;
"#;

#[test]
fn fmi_selects_checked_nested_packed_substitution_only_for_literal_inputs() {
    let blas = include_str!("../../../../modelica/Rumoca/Benchmarks/MuJoCo/Native/BLAS.mo")
        .replace("within Rumoca.Benchmarks.MuJoCo.Native;", "");
    let result = Compiler::new()
        .model("PackedRoute")
        .compile_str(&format!("{blas}\n{SOURCE}"), "PackedRoute.mo")
        .unwrap();
    let files = rumoca::render_target_files(&result, "PackedRoute", "fmi3", None).unwrap();
    let source = |path| &files.iter().find(|file| file.path == path).unwrap().content;
    let assignments = source("sources/rmc_assign.c");
    assert!(
        assignments.lines().any(|line| {
            line.contains("status=rumoca_scalar_pure_") && line.contains("_packed")
        })
    );
    assert!(
        assignments.lines().any(|line| {
            line.contains("status=rumoca_scalar_pure_") && !line.contains("_packed")
        })
    );
    let functions = source("sources/rmc_functions.c");
    assert!(functions.contains("static int rmc_packed_substitution_"));
    assert!(functions.lines().any(|line| {
        line.contains("rumoca_pure_")
            && line.contains("_packed")
            && line.contains("RMC_TYPED_CHILD")
    }));
}

#[test]
fn fmi_renders_checked_packed_inertia_loops_from_the_modelica_function() {
    let inertia = include_str!("../../../../modelica/Rumoca/MultiBodyLie/TreeInertia.mo");
    let (_, functions) = inertia.split_once("  function factor ").unwrap();
    let source = format!("package TreeInertia\n  function factor {functions}\n{ANCESTRY_SOURCE}");
    let result = Compiler::new()
        .model("AncestryRoute")
        .compile_str(&source, "AncestryRoute.mo")
        .unwrap();
    let files = rumoca::render_target_files(&result, "AncestryRoute", "fmi3", None).unwrap();
    let source = |path| &files.iter().find(|file| file.path == path).unwrap().content;
    let functions = source("sources/rmc_functions.c");
    let assignments = source("sources/rmc_assign.c");
    assert!(functions.contains("void rmc_packed_ancestry_factor_"));
    assert!(functions.contains("void rmc_packed_ancestry_solve_"));
    assert!(functions.contains("static const int64_t a2[9]"));
    assert!(functions.contains("static const int64_t a3[36]"));
    assert!(functions.contains("trunc(in[3][k])"));
    assert!(functions.contains("#pragma clang loop vectorize(assume_safety)"));
    assert!(
        assignments.lines().any(|line| {
            line.contains("status=rumoca_scalar_pure_") && line.contains("_packed")
        })
    );
    assert!(
        assignments.lines().any(|line| {
            line.contains("status=rumoca_scalar_pure_") && !line.contains("_packed")
        })
    );
    check_rejected_factor(&files, functions);
}

const ANCESTRY_SOURCE: &str = r#"
model AncestryRoute
  constant Integer starts[9] = {1,2,4,7,11,16,22,29,37};
  constant Integer columns[36] = {
    1, 1,2, 1,2,3, 1,2,3,4, 1,2,3,4,5, 1,2,3,4,5,6,
    1,2,3,4,5,6,7, 1,2,3,4,5,6,7,8
  };
  input Integer runtimeColumns[36];
  input Real mass[36];
  input Real rhs[8];
  output Real specialized[8];
  output Boolean specializedOk;
  output Real generic[8];
  output Boolean genericOk;
equation
  (specialized, specializedOk) = TreeInertia.solve(mass, rhs, starts, columns);
  (generic, genericOk) = TreeInertia.solve(mass, rhs, starts, runtimeColumns);
end AncestryRoute;
"#;

fn check_rejected_factor(files: &[RenderedTargetFile], functions: &str) {
    let (_, entry) = functions
        .split_once("void rmc_packed_ancestry_factor_")
        .unwrap();
    let (entry, _) = entry.split_once('(').unwrap();
    let work = tempfile::tempdir().unwrap();
    for file in files {
        if let Some(name) = file.path.strip_prefix("sources/") {
            fs::write(work.path().join(name), &file.content).unwrap();
        }
    }
    fs::write(
        work.path().join("rmc_functions.c"),
        format!("{functions}\n#define FACTOR rmc_packed_ancestry_factor_{entry}\n{FACTOR_DRIVER}"),
    )
    .unwrap();
    let headers = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let build = Command::new("cc")
        .current_dir(work.path())
        .args(["-std=c11", "-O3", "-ffp-contract=off", "-I"])
        .arg(headers)
        .args([
            "model.c",
            "rmc_functions.c",
            "rmc_rows.c",
            "rmc_assign.c",
            "rmc_isolators.c",
            "rmc_jacobian.c",
            "-lm",
            "-o",
            "reject-factor",
        ])
        .output()
        .unwrap();
    assert!(
        build.status.success(),
        "{}",
        String::from_utf8_lossy(&build.stderr)
    );
    let probe = Command::new(work.path().join("reject-factor"))
        .output()
        .unwrap();
    assert!(
        probe.status.success(),
        "{}",
        String::from_utf8_lossy(&probe.stderr)
    );
}

const FACTOR_DRIVER: &str = r#"
#include <assert.h>

int main(void) {
    const size_t diagonals[] = {0, 2, 5, 9, 14, 20, 27, 35};
    double mass[36] = {0}, expected[36], factor[36], inverse[8];
    double expected_inverse[8] = {0};
    bool accepted;
    const void* in[] = {mass, NULL, NULL};
    void* out[] = {factor, inverse, &accepted};
    for (size_t row = 0; row < 7; ++row) mass[diagonals[row]] = 4.0;
    for (int failure = 0; failure < 2; ++failure) {
        if (failure) {
            mass[28] = 1.0;
            mass[34] = 2.0;
            mass[35] = 4.0;
            mass[27] = 0.5;
            expected_inverse[7] = 0.25;
        }
        memcpy(expected, mass, sizeof(expected));
        if (failure) {
            expected[0] = 3.75;
            expected[21] = -0.5;
            expected[27] = -0.5;
            expected[28] = 0.25;
            expected[34] = 0.5;
        }
        for (int direct = 0; direct < 2; ++direct) {
            accepted = true;
            FACTOR(in, out, direct);
            assert(!accepted);
            assert(memcmp(factor, expected, sizeof(factor)) == 0);
            assert(memcmp(inverse, expected_inverse, sizeof(inverse)) == 0);
        }
    }
    return 0;
}
"#;
