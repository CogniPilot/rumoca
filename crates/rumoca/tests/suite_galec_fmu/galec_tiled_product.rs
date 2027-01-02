// SPDX-License-Identifier: Apache-2.0
//! Drive the packaged compiler and compare against an independent ordered C
//! dot product. A later valid step follows each exceptional input stream.

use super::cc_support::{GALEC_KERNEL_LIBRARY, assurance_c99_cc};
use super::cli_support::{run_compile_target_with, write_fixture};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

const MODEL: &str = "TileTest";
const SOURCE: &str = r#"
function multiplyDense
  input Real U[6,5];
  input Real V[3,5];
  output Real W[6,3];
algorithm
  W := U * transpose(V);
  annotation(Inline=false);
end multiplyDense;
block TileTest
  parameter Real samplePeriod = 0.01;
  input Real A[6,5];
  input Real B[3,5];
  output Real C[6,3](each start = 0.0, each fixed = true);
algorithm
  when sample(0.0, samplePeriod) then
    C := multiplyDense(A,B);
  end when;
end TileTest;
"#;

const DRIVER: &str = r#"
#include <float.h>
#include <math.h>
#include <string.h>
#include "TileTest.h"

int main(void) {
    static TileTestState s;
    TileTest_startup(&s);
    const int terms = (int)(sizeof s.A[0] / sizeof s.A[0][0]);
    const float cases[] = {
        0.0f, -0.0f, 0x1p24f, -0x1p24f, FLT_MAX, -FLT_MAX,
        FLT_MIN, NAN, INFINITY, -INFINITY, 1.0f
    };
    for (size_t tick=0; tick<sizeof cases/sizeof cases[0]; ++tick) {
        for (int i=0; i<6; ++i) {
            for (int k=0; k<terms; ++k) {
                s.A[i][k] = (float)(11*i + k - 2);
            }
        }
        for (int j=0; j<3; ++j) {
            for (int k=0; k<terms; ++k) {
                s.B[j][k] = (float)(3*j - k + 1);
            }
        }
        s.A[1][0]=cases[tick];
        s.A[1][2]=cases[tick];
        s.A[5][terms-2]=cases[tick];
        TileTest_dostep(&s);
        if (s.rumoca_galec_error_signal_status != 0u) return 1;
        for (int i=0; i<6; ++i) {
            for (int j=0; j<3; ++j) {
                float sum = 0.0f;
                for (int k=0; k<terms; ++k) {
                    sum += s.A[i][k]*s.B[j][k];
                }
                float got = s.C[i][j];
                if (isnan(sum) ? !isnan(got) : memcmp(&sum,&got,sizeof got)!=0) return 2;
            }
        }
    }
    return 0;
}
"#;

fn generate(root: &Path, source: &str) -> (PathBuf, PathBuf) {
    let file = write_fixture(root, MODEL, source);
    let target = root.join("target");
    let builtin = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/galec-production");
    super::cli_target_galec_production::copy_tree(&builtin, &target);
    let manifest = target.join("target.toml");
    let original = fs::read_to_string(&manifest).unwrap();
    fs::write(&manifest, format!("tile_contractions = true\n{original}")).unwrap();
    let render = |label: &str, flags: &[&str]| {
        let output = root.join(label);
        let result = run_compile_target_with(&file, target.to_str().unwrap(), &output, flags);
        assert!(
            result.status.success(),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
        output.join(MODEL)
    };
    let plain = render("plain", &["--emission-policy", "reviewable"]);
    let tiled = render("tiled", &[]);
    assert_eq!(
        fs::read(plain.join("AlgorithmCode/TileTest.alg")).unwrap(),
        fs::read(tiled.join("AlgorithmCode/TileTest.alg")).unwrap(),
    );
    (plain.join("ProductionCode"), tiled.join("ProductionCode"))
}

fn digest(dir: &Path) -> String {
    let source = fs::read_to_string(dir.join("TileTest.c")).unwrap();
    source
        .split_once("Solve program digest (BLAKE3): ")
        .unwrap()
        .1[..64]
        .to_owned()
}

fn verify(dir: &Path, probe: &str) {
    let driver = dir.join("probe.c");
    fs::write(&driver, probe).unwrap();
    let executable = dir.join("probe");
    let result = assurance_c99_cc()
        .arg(driver)
        .arg(dir.join("TileTest.c"))
        .arg(dir.join(GALEC_KERNEL_LIBRARY))
        .arg("-lm")
        .arg("-o")
        .arg(&executable)
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    assert!(Command::new(executable).status().unwrap().success());
}

#[test]
fn rectangular_transpose_keeps_reduction_order_and_recovers_after_nonfinite_inputs() {
    let temp = tempfile::tempdir().unwrap();
    let (plain, tiled) = generate(temp.path(), SOURCE);
    assert_ne!(digest(&plain), digest(&tiled));
    let code = fs::read_to_string(tiled.join("TileTest.c")).unwrap();
    assert!(code.contains("Experimental contraction scheduling"));
    assert!(!code.contains("ELIGIBLE for the certification path"));
    verify(&plain, DRIVER);
    verify(&tiled, DRIVER);
}

#[test]
fn incomplete_tiles_and_computed_operands_keep_the_portable_solve_program() {
    for source in [
        SOURCE.replace("[6,", "[4,"),
        SOURCE.replace("U * transpose(V)", "(U + U) * transpose(V)"),
    ] {
        let temp = tempfile::tempdir().unwrap();
        let (plain, tiled) = generate(temp.path(), &source);
        assert_eq!(digest(&plain), digest(&tiled));
    }
}

#[test]
fn an_in_place_product_keeps_the_snapshot_instead_of_zeroing_its_input() {
    let temp = tempfile::tempdir().unwrap();
    let source = SOURCE
        .replace(",5]", ",3]")
        .replace("W := U *", "W := U; W := W *");
    let (plain, tiled) = generate(temp.path(), &source);
    assert_eq!(digest(&plain), digest(&tiled));
    verify(&tiled, DRIVER);
}

#[test]
fn a_later_bad_index_keeps_products_and_signals_then_recovers() {
    // The checked index operation returns zero and signals INVALID_ARGUMENT.
    // It is not an abort. The next valid invocation must clear that signal.
    let temp = tempfile::tempdir().unwrap();
    let source = SOURCE.replace(
        "  annotation",
        "  W[1,1] := W[1,1] + V[integer(U[1,1]),1];\n  annotation",
    );
    let (plain, tiled) = generate(temp.path(), &source);
    assert_ne!(digest(&plain), digest(&tiled));
    let probe = r#"
#include "TileTest.h"
int main(void) {
    static TileTestState s;
    TileTest_startup(&s);
    s.B[0][0]=2.0f;
    s.B[1][0]=3.0f;
    const float cases[] = {1.0f, 4.0f, 2.0f, 0.0f, 1.0f};
    const float expected[] = {4.0f, 8.0f, 7.0f, 0.0f, 4.0f};
    for (unsigned t=0; t<5; ++t) {
        s.A[0][0]=cases[t];
        TileTest_dostep(&s);
        if (s.rumoca_galec_error_signal_status != (t%2u)) return 1;
        if (s.C[0][0]!=expected[t] || s.C[0][1]!=3.0f*cases[t]) return 2;
    }
    return 0;
}
"#;
    verify(&plain, probe);
    verify(&tiled, probe);
}
