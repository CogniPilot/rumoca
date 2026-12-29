//! Assertion models of the Rumoca library run as part of the suite: each
//! model checks its package's functions with `assert`, so a failed check
//! makes the simulation, and this test, fail.

use std::path::PathBuf;
use std::process::Command;

use tempfile::tempdir;

fn library_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../modelica")
}

/// Simulate `model` from the repository's Rumoca library for zero time and
/// return the CLI output.
fn simulate(model: &str) -> std::process::Output {
    let dir = tempdir().unwrap();
    let root = library_root();
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .env_remove("MODELICAPATH")
        .arg("sim")
        .arg(root.join("Rumoca/package.mo"))
        .arg("--source-root")
        .arg(&root)
        .args(["--model", model, "--t-end", "0", "--output"])
        .arg(dir.path().join("result.csv"))
        .arg("--cache-dir")
        .arg(dir.path().join("cache"))
        .output()
        .unwrap_or_else(|err| panic!("run rumoca sim: {err}"))
}

#[test]
fn library_numerical_assertions_hold() {
    for model in [
        "Rumoca.Tests.DenseOutputTests",
        "Rumoca.Tests.FixedStepTests",
        "Rumoca.Tests.ArrayKernelTests",
        "Rumoca.Tests.FactorizationTests",
        "Rumoca.Tests.SparseLinearAlgebraTests",
        "Rumoca.Tests.StiffIntegratorTests",
    ] {
        let output = simulate(model);
        assert!(
            output.status.success(),
            "{model}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
}
