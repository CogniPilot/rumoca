//! A model's output label never chooses a filesystem destination.

use std::{
    fs,
    path::Path,
    process::{Command, Output},
};

fn simulate(dir: &Path, statements: &str, args: &[&str]) -> Output {
    let model = format!(
        "{}\nmodel Capture
          Real x(start=0, fixed=true);
        equation
          der(x) = 1;
        algorithm
          when sample(0.5, 0.5) then
            {statements}
          end when;
        end Capture;",
        include_str!("fixtures/matrix_output.mo")
    );
    fs::write(dir.join("Capture.mo"), model).unwrap();
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .env_remove("MODELICAPATH")
        .current_dir(dir)
        .args([
            "sim",
            "Capture.mo",
            "--model",
            "Capture",
            "--t-end",
            "1",
            "--dt",
            "0.125",
        ])
        .args(["--cache-dir", "cache"])
        .args(args)
        .output()
        .unwrap()
}

#[test]
fn mat_encoding_requires_a_host_destination_and_preserves_existing_files() {
    let dir = tempfile::tempdir().unwrap();
    let base = dir.path();
    let publish = r#"Results.logAt("model.mat", x, {x, 2*x, 3*x});"#;
    let ordinary = simulate(base, publish, &["-o", "trace.csv"]);
    assert!(ordinary.status.success(), "{ordinary:?}");
    assert!(base.join("trace.csv").is_file());
    assert!(!base.join("model.mat").exists());

    let export = simulate(base, publish, &["-o", "chosen.mat"]);
    assert!(export.status.success(), "{export:?}");
    assert_eq!(String::from_utf8_lossy(&export.stdout).trim(), "chosen.mat");
    assert!(!base.join("model.mat").exists());
    let bytes = fs::read(base.join("chosen.mat")).unwrap();
    let matrix = rumoca_mat::read_matrix(&bytes, "values").unwrap();
    assert_eq!((matrix.rows(), matrix.cols()), (9, 2));
    let values = matrix.column_major();
    for (index, expected) in [(4, 0.5), (10, 1.0), (13, 2.0), (16, 3.0)] {
        assert!((values[index] - expected).abs() < 1e-10, "{matrix:?}");
    }

    let existing = base.join("original.mat");
    fs::write(&existing, b"original").unwrap();
    let refused = simulate(base, publish, &["-o", "original.mat"]);
    assert!(!refused.status.success(), "{refused:?}");
    assert_eq!(fs::read(existing).unwrap(), b"original");
}

#[test]
fn exporting_multiple_outputs_requires_an_explicit_label() {
    let dir = tempfile::tempdir().unwrap();
    let base = dir.path();
    let publish = r#"
        Results.store("first.mat","a",[1.0,x]);
        Results.store("second.mat","b",[2.0,2*x]);
    "#;
    let refused = simulate(base, publish, &["-o", "chosen.mat"]);
    assert!(!refused.status.success(), "{refused:?}");
    assert!(
        String::from_utf8_lossy(&refused.stderr).contains("--matrix"),
        "{refused:?}"
    );
    assert!(!base.join("chosen.mat").exists());
    let export = simulate(
        base,
        publish,
        &["--matrix", "second.mat", "-o", "chosen.mat"],
    );
    assert!(export.status.success(), "{export:?}");
    let bytes = fs::read(base.join("chosen.mat")).unwrap();
    let matrix = rumoca_mat::read_matrix(&bytes, "b").unwrap();
    assert_eq!((matrix.rows(), matrix.cols()), (1, 2));
    assert!(
        matrix
            .column_major()
            .iter()
            .all(|v| (v - 2.0).abs() < 1e-10)
    );
    assert!(!base.join("first.mat").exists());
    assert!(!base.join("second.mat").exists());
}

#[test]
fn a_mat_report_requires_a_published_matrix() {
    let dir = tempfile::tempdir().unwrap();
    let base = dir.path();
    let output = simulate(base, r#"Results.say("tick");"#, &["-o", "absent.mat"]);
    assert!(!output.status.success(), "{output:?}");
    assert!(
        String::from_utf8_lossy(&output.stderr).contains("no matrix output"),
        "{output:?}"
    );
    assert!(!base.join("absent.mat").exists());
}
