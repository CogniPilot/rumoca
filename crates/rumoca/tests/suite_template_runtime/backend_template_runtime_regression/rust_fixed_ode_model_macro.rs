//! `rumoca_macros::model!` expands a `.mo` file into a module holding the
//! `rust-fixed-ode` typed API. The proc macro is built with `rustc`, its
//! executable constants pointing at this build's `rumoca`.

use std::env::consts::{DLL_PREFIX, DLL_SUFFIX};
use std::fs;
use std::path::Path;
use std::process::Command;
use std::time::{SystemTime, UNIX_EPOCH};

const DECAY: &str = r#"
model Decay
  parameter Real k = 2;
  input Real u;
  Real x(start = 0, fixed = true);
equation
  der(x) = -k * x + u;
end Decay;
"#;

const MAIN: &str = r#"
rumoca_macros::model!(mod plant = "models/Decay.mo");

fn main() {
    let mut model = plant::Model::new(&plant::Parameters::default()).unwrap();
    for _ in 0..1000 {
        model.step(&plant::Inputs { u: 1.0 }, 1e-3, 1).unwrap();
    }
    println!("{} {}", model.time(), model.states().x);
}
"#;

fn rustc(directory: &Path, args: &[&str], env: &[(&str, &str)]) {
    let output = Command::new("rustc")
        .current_dir(directory)
        .args(["--edition", "2024"])
        .args(args)
        .envs(env.iter().copied())
        .output()
        .expect("run rustc");
    assert!(
        output.status.success(),
        "rustc {args:?} failed:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A crate that declares `model!(mod plant = "models/Decay.mo")` steps the
/// typed `Model` like the closed form `x(t) = (1 - e^(-k t)) / k` with `u = 1`.
#[test]
fn rumoca_macros_model_declares_the_typed_api_of_a_mo_file() {
    let directory = tempfile::tempdir().expect("temp dir");
    let root = directory.path();
    fs::create_dir(root.join("models")).unwrap();
    fs::write(root.join("models/Decay.mo"), DECAY).unwrap();
    fs::write(root.join("main.rs"), MAIN).unwrap();

    // A fresh identity per run keeps the render cache from serving an older build.
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let constants = format!(
        "const BINARY: &str = {:?};\nconst BINARY_ID: &str = \"test-{nanos}\";\n",
        env!("CARGO_BIN_EXE_rumoca")
    );
    fs::write(root.join("binary.rs"), constants).unwrap();
    let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("../rumoca-macros/src/lib.rs");
    let library = root.join(format!("{DLL_PREFIX}rumoca_macros{DLL_SUFFIX}"));
    let out_dir = root.to_str().unwrap();
    rustc(
        root,
        &[
            "--crate-type=proc-macro",
            "--crate-name=rumoca_macros",
            "--extern=proc_macro",
            source.to_str().unwrap(),
            "-o",
            library.to_str().unwrap(),
        ],
        &[
            ("OUT_DIR", out_dir),
            ("CARGO_PKG_VERSION", env!("CARGO_PKG_VERSION")),
        ],
    );
    let extern_arg = format!("--extern=rumoca_macros={}", library.display());
    rustc(
        root,
        &[&extern_arg, "main.rs", "-o", "main"],
        &[("CARGO_MANIFEST_DIR", out_dir)],
    );

    let output = Command::new(root.join("main")).output().expect("run main");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8(output.stdout).unwrap();
    let values: Vec<f64> = stdout
        .split_whitespace()
        .map(|v| v.parse().unwrap())
        .collect();
    let exact = (1.0 - (-2.0_f64).exp()) / 2.0;
    assert!((values[0] - 1.0).abs() < 1e-9, "{stdout}");
    assert!(
        (values[1] - exact).abs() < 1e-9,
        "x = {} vs {exact}",
        values[1]
    );
}
