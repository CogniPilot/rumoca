use rumoca::Compiler;
use rumoca_compile::codegen::targets::RenderedTargetFile;
use std::{fs, path::Path, process::Command};

/// The ancestry factor that rendering selects (suite_core
/// `packed_substitution_render`) rejects an indefinite mass matrix as the
/// Modelica function does, compiled.
#[test]
fn fmi_packed_inertia_factor_rejects_an_indefinite_mass_compiled() {
    let inertia = include_str!("../../../../modelica/Rumoca/MultiBodyLie/TreeInertia.mo");
    let (_, functions) = inertia.split_once("  function factor ").unwrap();
    let route = include_str!("../fixtures/packed_substitution/AncestryRoute.mo");
    let source = format!("package TreeInertia\n  function factor {functions}\n{route}");
    let result = Compiler::new()
        .model("AncestryRoute")
        .compile_str(&source, "AncestryRoute.mo")
        .unwrap();
    let files = rumoca::render_target_files(&result, "AncestryRoute", "fmi3", None).unwrap();
    let functions = &files
        .iter()
        .find(|file| file.path == "sources/rmc_functions.c")
        .unwrap()
        .content;
    check_rejected_factor(&files, functions);
}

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
